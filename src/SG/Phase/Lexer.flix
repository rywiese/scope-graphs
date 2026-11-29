pub mod SG.Phase.Lexer {
    use SG.Ast.Lexed
    use SG.Ast.Shared.Location.Source
    use Eq.eq

    use SG.Ast.Lexed.Token
    use SG.Ast.Shared.Location
    use SG.Ast.Shared.Error
    use SG.Ast.Shared.Crash
    use SG.Ast.Shared.Location.Loc
    use SG.Ast.Shared.Location.LocRange
    use SG.Ast.Shared.Location.LocString
    use SG.Util.{StringCursor => SC}

    def err(msg: String, loc: Loc): t \ Crash =
        Crash.crash(Error.mkPointError(category = "Lexer", msg, loc))

    pub def lex(m: Map[Source, String]): Validation[Error, Lexed] = {
        forA (
            m1 <- m |> Map.mapWithKey(lexOne) |> collectErrs
        ) yield {m  = m1}
    }

    def collectErrs(m: Map[Source, Result[Error, Vector[Token]]]): Validation[Error, Map[Source, Vector[Token]]] = {
        (Validation.Success(Map.empty()), m) ||> Map.foldLeftWithKey((acc, src, res) -> {
            match res {
                case Result.Ok(scope) =>
                    acc |> Validation.map(Map.insert(src, scope))
                case Result.Err(err) =>
                    Applicative.productLeft(acc, Validation.Failure(Nec.singleton(err)))
            }
        })
    }

    def lexOne(src: Source, s: String): Result[Error, Vector[Token]] = region rc {
        run s |> SC.mk(rc) |> lexCursor(src) |> Result.Ok
        with Crash.runWith(Result.Err)
    }

    def lexCursor(src: Source, sc: SC[r]): Vector[Token] \ { Read[r], Write[r], Crash } = {
        let s = empty(sc |> SC.getRegion, src, sc);
        lexLoop(s);
        if (sc |> SC.eof) toVector(s)
        else err("Stuck at '${sc |> SC.peek |> escapedCharString}'", sc |> getLoc(s#src))
    }

    type alias State[r: Region] = {
        tokens = MutList[Token, r],
        sc = SC[r],
        previousEnd = Ref[Loc, r],
        src = Source
    }

    def empty(rc: Region[r], src: Source, sc: SC[r]): State[r] \ Write[r] = {
        tokens = MutList.empty(rc),
        sc = sc,
        previousEnd = Ref.fresh(rc, Location.mkLoc(line = 1, column = 1, 0, src)),
        src = src
    }

    def collect(t: LocRange -> Token, s: State[r]): Unit \ { Read[r], Write[r] } = {
        let start = s#previousEnd |> Ref.get;
        let end = s#sc |> getLoc(s#src);
        let range = Location.mkLocRange(start = start, end);
        Ref.put(end, s#previousEnd);
        MutList.push(t(range), s#tokens)
    }

    def toVector(s: State[r]): Vector[Token] \ Read[r] =
        MutList.toVector(s#tokens)

    def lexLoop(s: State[r]): Unit \ { Read[r], Write[r], Crash } = {
        let startOffset = s#sc |> SC.getOffset;

        lexWs(s);
        lexWord(s);
        lexParens(s);
        lexSymbols(s);
        lexInt(s);
        lexComment(s);

        let endOffset = s#sc |> SC.getOffset;
        // Loop if progress was made.
        if (startOffset < endOffset) lexLoop(s)
        else ()
    }

    def lexWs(s: State[r]): Unit \ { Read[r], Write[r] } = {
        if (s#sc |> SC.peekIs(Char.isWhitespace, false)) {
            s#sc |> SC.advanceWhile(Char.isWhitespace);
            s |> collect(Token.Space)
        } else ()
    }

    def lexComment(s: State[r]): Unit \ { Read[r], Write[r] } = {
        if (s#sc |> SC.advanceIfMatchString("//"))
            let comment = s#sc |> SC.advanceWhileAndCollect(c -> not (c == '\r' or c == '\n'));
            s |> collect(Token.Comment(comment))
        else ()
    }

    def lexWord(s: State[r]): Unit \ { Read[r], Write[r] } = {
        if (s#sc |> SC.peekIs(Char.isLetter, false)) {
            let name = s#sc |> SC.advanceWhileAndCollect(c -> Char.isLetter(c) or Char.isDigit(c));
            s |> collect(Token.Name(name))
        } else ()
    }

    def lexInt(s: State[r]): Unit \ { Read[r], Write[r], Crash } = {
        if (s#sc |> SC.peekIs(Char.isDigit, false)) {
            let loc = s#sc |> getLoc(s#src);
            let intRaw = s#sc |> SC.advanceWhileAndCollect(Char.isDigit);
            let int = match Int32.fromString(intRaw) {
                case Some(i) => i
                case None => err("${intRaw} is too large", loc)
            };
            s |> collect(Token.Int(int))
        } else ()
    }

    def lexParens(s: State[r]): Unit \ { Read[r], Write[r] } = {
        if (s#sc |> SC.advanceIfMatchChar('(')) {
            s |> collect(Token.ParenSoftLeft)
        } else if (s#sc |> SC.advanceIfMatchChar(')')) {
            s |> collect(Token.ParenSoftRight)
        } else if (s#sc |> SC.advanceIfMatchChar('{')) {
            s |> collect(Token.ParenCurlyLeft)
        } else if (s#sc |> SC.advanceIfMatchChar('}')) {
            s |> collect(Token.ParenCurlyRight)
        } else if (s#sc |> SC.advanceIfMatchChar('[')) {
            s |> collect(Token.ParenSquareLeft)
        } else if (s#sc |> SC.advanceIfMatchChar(']')) {
            s |> collect(Token.ParenSquareRight)
        } else ()
    }

    def lexSymbols(s: State[r]): Unit \ { Read[r], Write[r] } = {
        if (s#sc |> SC.advanceIfMatchChar(',')) {
            s |> collect(Token.Comma)
        } else if (s#sc |> SC.advanceIfMatchChar('.')) {
            s |> collect(Token.Period)
        } else if (s#sc |> SC.advanceIfMatchChar('=')) {
            s |> collect(Token.Eq)
        } else if (s#sc |> SC.advanceIfMatchChar(':')) {
            s |> collect(Token.Colon)
        } else if (s#sc |> SC.advanceIfMatchChar(';')) {
            s |> collect(Token.Semicolon)
        } else ()
    }

    def getLoc(src: Source, sc: SC[r]): Loc \ Read[r] =
        Location.mkLoc(
            line = SC.getLine(sc) + 1,
            column = SC.getColumn(sc) + 1,
            SC.getOffset(sc),
            src
        )

    def escapedCharString(c: Char): String = {
        if (c == '\u0000') "EOF"
        else ToString.toString(c)
    }
}
