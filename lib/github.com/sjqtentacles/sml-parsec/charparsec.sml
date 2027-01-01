(* charparsec.sml

   The CharParsec structure: ParsecFn instantiated at CharStream, re-exported
   with character-specific primitives and a string-based `runParser`.

   The generic core (`>>=`, `<|>`, `many`, `chainl1`, ...) is inherited verbatim
   from the functor result `P`. The character primitives (`char`, `string`,
   `digit`, `integer`, ...) are defined here in terms of `P.sat`/`P.anyItem`. *)

structure CharParsec :> CHAR_PARSEC
  where type 'a parser = 'a CharParsecCore.parser =
struct
  structure P = CharParsecCore

  infix 1 >>= >>
  infix 1 <*
  infix 4 <*> <$>
  infixr 1 <|>
  infix 0 <?>

  open P

  (* Run over a string by constructing the initial CharStream cursor. The
     `stream` type is exposed concretely by CharStream, so we can build it
     directly. *)
  fun runParser p s =
      P.runParser p { src = s, pos = { line = 1, col = 1, off = 0 } }

  fun runParserAt pos p s = P.runParser p (CharStream.fromStringAt pos s)

  fun runParserRest p s = P.runParserRest p (CharStream.fromString s)

  (* ---- character primitives ---- *)

  val anyChar = anyItem

  fun char c = (sat (fn x => x = c)) <?> ("'" ^ String.str c ^ "'")

  fun oneOf set = sat (fn c => CharVector.exists (fn x => x = c) set)
  fun noneOf set = sat (fn c => not (CharVector.exists (fn x => x = c) set))

  val digit = (sat Char.isDigit) <?> "digit"
  val letter = (sat Char.isAlpha) <?> "letter"

  (* Match an exact string, atomically. We consume character by character; if
     any character mismatches after some have matched, `try` restores the
     failure to non-consuming so `<|>` can still recover (the original library's
     "string is atomic" guarantee). The empty string succeeds without
     consuming. *)
  fun string str =
      let
        val n = String.size str
        fun go i =
            if i >= n then return str
            else char (String.sub (str, i)) >> go (i + 1)
      in
        if n = 0 then return str
        else (try (go 0)) <?> ("\"" ^ str ^ "\"")
      end

  (* ---- scanning by index ----
     These read the source string directly instead of going through `sat` one
     character at a time. `runEnd` finds where the run of characters
     satisfying `pred` stops; `CharStream.advance` then moves the cursor there
     and brings line and column up to date. *)
  fun runEnd pred ({ src, pos } : stream) =
      let
        val n = String.size src
        fun go i = if i < n andalso pred (String.sub (src, i)) then go (i + 1)
                   else i
      in go (#off pos) end

  fun takeWhile pred =
      primitive (fn (s as { src, pos }) =>
        let val off = #off pos
            val len = runEnd pred s - off
        in
          (* `len = 0` first: on a hand-built stream `off` may lie past the
             end of `src`, where even an empty substring is out of range *)
          if len = 0 then SOME ("", s)
          else SOME (String.substring (src, off, len), CharStream.advance len s)
        end)

  fun takeWhile1 pred =
      primitive (fn (s as { src, pos }) =>
        let val off = #off pos
            val len = runEnd pred s - off
        in if len = 0 then NONE
           else SOME (String.substring (src, off, len), CharStream.advance len s)
        end)

  fun skipWhile pred =
      primitive (fn (s as { pos, ... }) =>
        SOME ((), CharStream.advance (runEnd pred s - #off pos) s))

  val spaces = skipWhile Char.isSpace

  val space    = sat Char.isSpace <?> "space"
  val newline  = sat (fn c => c = #"\n") <?> "lf new-line"
  val tab      = sat (fn c => c = #"\t") <?> "tab"
  val upper    = sat Char.isUpper <?> "uppercase letter"
  val lower    = sat Char.isLower <?> "lowercase letter"
  val alphaNum = sat Char.isAlphaNum <?> "letter or digit"
  val hexDigit = sat Char.isHexDigit <?> "hexadecimal digit"
  val octDigit = sat (fn c => #"0" <= c andalso c <= #"7") <?> "octal digit"

  (* True when `lit` occurs in `src` at index `i`, comparing with `same`. *)
  fun occursAt same (lit, src, i) =
      let
        val n = String.size lit
        fun go k = k >= n
                   orelse (same (String.sub (lit, k), String.sub (src, i + k))
                           andalso go (k + 1))
      in i + n <= String.size src andalso go 0 end

  val crlf =
      primitive (fn (s as { src, pos }) =>
        if occursAt (op =) ("\r\n", src, #off pos)
        then SOME (#"\n", CharStream.advance 2 s)
        else NONE)
      <?> "crlf new-line"

  val endOfLine = (newline <|> crlf) <?> "new-line"

  fun stringCI lit =
      let
        val n = String.size lit
        fun same (a, b) = Char.toLower a = Char.toLower b
      in
        if n = 0 then return lit
        else
          primitive (fn (s as { src, pos }) =>
            if occursAt same (lit, src, #off pos)
            then SOME (String.substring (src, #off pos, n),
                       CharStream.advance n s)
            else NONE)
          <?> ("\"" ^ lit ^ "\"")
      end

  fun lexeme p = p <* spaces
  (* Deprecated alias kept for backward compatibility. *)
  fun token p = lexeme p

  (* Parse a (possibly signed) arbitrary-precision integer. `IntInf.fromString`
     is exact, so this never overflows and yields the same value under MLton and
     Poly/ML, whose default `int` types are fixed-width (32-bit and 63-bit here)
     -- preserving cross-compiler determinism. The `NONE` arm is unreachable
     (`takeWhile1` guarantees a non-empty digit run) but is handled totally so
     no unchecked `valOf` sits on the parse path. *)
  val integerInf =
      let
        val sign = (char #"~" >> return (~1 : IntInf.int))
                   <|> (char #"-" >> return (~1 : IntInf.int))
                   <|> return (1 : IntInf.int)
        val digits = takeWhile1 Char.isDigit <?> "digit"
      in
        sign >>= (fn sgn =>
          digits >>= (fn ds =>
            case IntInf.fromString ds of
                SOME n => return (sgn * n)
              | NONE => fail "invalid integer literal"))
      end

  (* Signed machine-`int` integer: a backward-compatible convenience over
     `integerInf`. Its range is the host compiler's `Int` (compiler-dependent),
     so an out-of-range literal FAILS the parse (a normal `Err`) rather than
     raising an uncaught `Overflow`. For portable, lossless parsing of large
     integers use `integerInf`. *)
  val integer =
      integerInf >>= (fn n =>
        case (SOME (IntInf.toInt n) handle Overflow => NONE) of
            SOME i => return i
          | NONE => fail "integer literal out of range for this compiler's int")

  (* ---- lexer / token kit ---- *)

  fun symbol s = lexeme (string s)

  fun parens p = between (lexeme (char #"(")) (lexeme (char #")")) p
  fun brackets p = between (lexeme (char #"[")) (lexeme (char #"]")) p
  fun braces p = between (lexeme (char #"{")) (lexeme (char #"}")) p

  fun identifier isFirst isRest =
      lexeme (sat isFirst >>= (fn c =>
              takeWhile isRest >>= (fn cs =>
                return (String.str c ^ cs))))

  (* A keyword: the literal word, not followed by an alphanumeric, plus
     trailing whitespace. `try` makes the whole thing non-consuming on failure
     so alternatives can recover. *)
  fun keyword kw =
      lexeme (try (string kw >> notFollowedBy (sat Char.isAlphaNum)))

  fun commaSep1 p = sepBy1 p (lexeme (char #","))
  fun commaSep  p = sepBy  p (lexeme (char #","))
  fun semiSep1  p = sepBy1 p (lexeme (char #";"))
  fun semiSep   p = sepBy  p (lexeme (char #";"))

  (* Full-input parse: skip leading whitespace, run p, require end of input. *)
  fun parse p s = runParser (spaces >> (p <* eof)) s

  (* ---- error rendering ---- *)

  fun errorPretty { file, source } (e : error) =
      let
        val { line, col, off } = #pos e
        val n = String.size source
        val at = if off < 0 then 0 else if off > n then n else off
        (* the line containing `at`: [lineStart, lineEnd) without its newline *)
        fun back i = if i > 0 andalso String.sub (source, i - 1) <> #"\n"
                     then back (i - 1) else i
        fun forth i = if i < n andalso String.sub (source, i) <> #"\n"
                      then forth (i + 1) else i
        val lineStart = back at
        val lineEnd0 = forth at
        (* drop the "\r" of a CRLF line ending *)
        val lineEnd = if lineEnd0 > lineStart
                         andalso String.sub (source, lineEnd0 - 1) = #"\r"
                      then lineEnd0 - 1 else lineEnd0
        val text = String.substring (source, lineStart, lineEnd - lineStart)
        val pad = String.map (fn c => if c = #"\t" then c else #" ")
                             (String.substring (source, lineStart, at - lineStart))
        val num = Int.toString line
        val gutter = String.map (fn _ => #" ") num
        val header =
            (case file of SOME f => f ^ ":" | NONE => "")
            ^ num ^ ":" ^ Int.toString col ^ ": " ^ errorMessage e
      in
        header ^ "\n"
        ^ "  " ^ num ^ " | " ^ text ^ "\n"
        ^ "  " ^ gutter ^ " | " ^ pad ^ "^"
      end
end
