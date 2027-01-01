(* tokenparserfn.sml

   Implementation of TOKEN_PARSER over CharParsec.

   The scanners here are plain functions over the source string and an index
   (`CharStream.stream` is a concrete record, so `#src` and the offset are in
   reach); `CharParsec.primitive` turns each into a parser and
   `CharStream.advance` moves the cursor and keeps line and column right.
   That keeps white space, comments and numbers free of per-character parser
   calls and makes every token fail at its first character.

   The design, the names of the token parsers and several error labels follow
   Text.Parsec.Token and Text.Parsec.Char from Haskell's parsec package
   ((c) Daan Leijen 1999-2001, (c) Paolo Martini 2007; BSD-style licence). *)

functor TokenParserFn
  (val def : { lineComment : string,
               blockComment : (string * string) option,
               nestedComments : bool,
               identStart : char -> bool,
               identLetter : char -> bool,
               reserved : string list,
               opLetter : char -> bool,
               reservedOps : string list,
               caseSensitive : bool })
  :> TOKEN_PARSER where type 'a parser = 'a CharParsec.parser =
struct
  infix 1 >>= >>
  infix 1 <*
  infix 4 <*> <$>
  infixr 1 <|>
  infix 0 <?>

  open CharParsec

  type languageDef =
       { lineComment : string,
         blockComment : (string * string) option,
         nestedComments : bool,
         identStart : char -> bool,
         identLetter : char -> bool,
         reserved : string list,
         opLetter : char -> bool,
         reservedOps : string list,
         caseSensitive : bool }

  val def : languageDef = def

  val { lineComment, blockComment, nestedComments, identStart, identLetter,
        reserved = reservedNames, opLetter, reservedOps, caseSensitive } = def

  (* ---- helpers over (source, index) ---- *)

  fun sameChar (a : char, b) = a = b
  fun sameCharCI (a, b) = Char.toLower a = Char.toLower b
  val sameName = if caseSensitive then sameChar else sameCharCI

  (* does `lit` occur in `src` at index `i`? *)
  fun occursAt same (lit, src, i) =
      let
        val n = String.size lit
        fun go k = k >= n
                   orelse (same (String.sub (lit, k), String.sub (src, i + k))
                           andalso go (k + 1))
      in i + n <= String.size src andalso go 0 end

  (* index just past the run of `pred` characters starting at `i` *)
  fun runEnd pred (src, i) =
      let
        val n = String.size src
        fun go j = if j < n andalso pred (String.sub (src, j)) then go (j + 1)
                   else j
      in go i end

  fun charAt pred (src, i) =
      i < String.size src andalso pred (String.sub (src, i))

  (* a parser from a scanner `(src, off) -> (value, end index) option` *)
  fun scanner f =
      primitive (fn (s as { src, pos } : stream) =>
        case f (src, #off pos) of
            SOME (v, j) => SOME (v, CharStream.advance (j - #off pos) s)
          | NONE => NONE)

  (* Run `p` atomically and report its failure at the position where it
     started, whatever it had read by then. *)
  fun atStart p =
      getPosition >>= (fn start =>
        region (fn { pos = _, expected, msg } =>
                   { pos = start, expected = expected, msg = msg })
               (try p))

  fun quote s = "\"" ^ s ^ "\""

  (* ---- white space and comments ---- *)

  val block =
      case blockComment of
          SOME (opn, cls) => if opn = "" orelse cls = "" then NONE
                             else SOME (opn, cls)
        | NONE => NONE

  (* index just past the comment whose opening delimiter ends at `k` *)
  fun blockEnd (opn, cls) (src, k) =
      let
        val n = String.size src
        fun go (k, depth) =
            if k >= n then NONE
            else if occursAt sameChar (cls, src, k) then
              if depth = 1 then SOME (k + String.size cls)
              else go (k + String.size cls, depth - 1)
            else if nestedComments andalso occursAt sameChar (opn, src, k) then
              go (k + String.size opn, depth + 1)
            else go (k + 1, depth)
      in go (k, 1) end

  (* Skip white space and comments from `i`. Returns the index of the first
     character that is neither, and whether that character starts a block
     comment that is never closed. *)
  fun skipTrivia (src, i) =
      if charAt Char.isSpace (src, i) then skipTrivia (src, i + 1)
      else
        let
          val lineHere =
              lineComment <> "" andalso occursAt sameChar (lineComment, src, i)
          (* When both markers match here the longer one wins, so "--[[" opens
             a block comment although "--" starts a line comment. *)
          val blockHere =
              case block of
                  SOME (opn, cls) =>
                    if occursAt sameChar (opn, src, i)
                       andalso (not lineHere
                                orelse String.size opn > String.size lineComment)
                    then SOME (opn, cls) else NONE
                | NONE => NONE
        in
          case blockHere of
              SOME (opn, cls) =>
                (case blockEnd (opn, cls) (src, i + String.size opn) of
                     SOME j => skipTrivia (src, j)
                   | NONE => (i, true))
            | NONE =>
                if lineHere
                then skipTrivia (src, runEnd (fn c => c <> #"\n")
                                             (src, i + String.size lineComment))
                else (i, false)
        end

  val whiteSpace =
      scanner (fn (src, i) =>
                 let val (j, unterminated) = skipTrivia (src, i)
                 in SOME (unterminated, j) end)
      >>= (fn unterminated =>
             if unterminated then fail "unterminated block comment"
             else return ())

  fun lexeme p = p <* whiteSpace
  fun symbol s = lexeme (string s)

  (* ---- names and operators ---- *)

  fun isReserved same names name =
      List.exists
        (fn r => String.size r = String.size name
                 andalso occursAt same (r, name, 0))
        names

  val identifier =
      lexeme
        (atStart
           (scanner (fn (src, i) =>
                       if charAt identStart (src, i) then
                         let val j = runEnd identLetter (src, i + 1)
                         in SOME (String.substring (src, i, j - i), j) end
                       else NONE)
            >>= (fn name =>
                   if isReserved sameName reservedNames name
                   then fail ("unexpected reserved word " ^ quote name)
                   else return name)))
      <?> "identifier"

  (* the literal `name`, then no character satisfying `more` *)
  fun exactly same more name =
      lexeme
        (scanner (fn (src, i) =>
                    let val j = i + String.size name
                    in if occursAt same (name, src, i)
                          andalso not (charAt more (src, j))
                       then SOME ((), j) else NONE
                    end))
      <?> quote name

  fun reserved name = exactly sameName identLetter name

  val operator =
      lexeme
        (atStart
           (takeWhile1 opLetter >>= (fn name =>
              if isReserved sameChar reservedOps name
              then fail ("unexpected reserved operator " ^ quote name)
              else return name)))
      <?> "operator"

  fun reservedOp name = exactly sameChar opLetter name

  (* ---- numbers ---- *)

  fun isOctDigit c = #"0" <= c andalso c <= #"7"

  fun digitValue c =
      if Char.isDigit c then Char.ord c - Char.ord #"0"
      else if Char.isUpper c then Char.ord c - Char.ord #"A" + 10
      else Char.ord c - Char.ord #"a" + 10

  (* the value of the digits src[i .. j) in the given base *)
  fun valueOf base (src, i, j) =
      let
        val b = IntInf.fromInt base
        fun go (k, acc) =
            if k >= j then acc
            else go (k + 1,
                     acc * b + IntInf.fromInt (digitValue (String.sub (src, k))))
      in go (i, 0 : IntInf.int) end

  fun scanBase (base, isDigit) (src, i) =
      let val j = runEnd isDigit (src, i)
      in if j = i then NONE else SOME (valueOf base (src, i, j), j) end

  fun scanNatural (src, i) =
      let
        fun prefixed (lower, upper, isDigit) =
            charAt (fn c => c = #"0") (src, i)
            andalso charAt (fn c => c = lower orelse c = upper) (src, i + 1)
            andalso charAt isDigit (src, i + 2)
      in
        if prefixed (#"x", #"X", Char.isHexDigit)
        then scanBase (16, Char.isHexDigit) (src, i + 2)
        else if prefixed (#"o", #"O", isOctDigit)
        then scanBase (8, isOctDigit) (src, i + 2)
        else scanBase (10, Char.isDigit) (src, i)
      end

  fun scanInteger (src, i) =
      let
        val (negative, start) =
            if charAt (fn c => c = #"-") (src, i) then (true, i + 1)
            else if charAt (fn c => c = #"+") (src, i) then (false, i + 1)
            else (false, i)
      in
        case scanNatural (src, start) of
            SOME (n, j) => SOME (if negative then ~n else n, j)
          | NONE => NONE
      end

  val decimal     = scanner (scanBase (10, Char.isDigit)) <?> "digit"
  val hexadecimal = scanner (scanBase (16, Char.isHexDigit))
                    <?> "hexadecimal digit"
  val octal       = scanner (scanBase (8, isOctDigit)) <?> "octal digit"

  val natural = lexeme (scanner scanNatural) <?> "natural"
  val integer = lexeme (scanner scanInteger) <?> "integer"

  fun intBounded (lo : IntInf.int, hi : IntInf.int) =
      lexeme
        (atStart
           (scanner scanInteger >>= (fn n =>
              case (if lo <= n andalso n <= hi
                    then (SOME (IntInf.toInt n) handle Overflow => NONE)
                    else NONE) of
                  SOME i => return i
                | NONE => fail "integer literal out of range")))
      <?> "integer"

  fun scanFloat (src, i) =
      let
        val intEnd = runEnd Char.isDigit (src, i)
        (* a fraction or exponent counts only if it has digits *)
        val fracEnd =
            if charAt (fn c => c = #".") (src, intEnd)
               andalso charAt Char.isDigit (src, intEnd + 1)
            then runEnd Char.isDigit (src, intEnd + 1)
            else intEnd
        val expEnd =
            if charAt (fn c => c = #"e" orelse c = #"E") (src, fracEnd)
            then
              let val d = if charAt (fn c => c = #"+" orelse c = #"-")
                                    (src, fracEnd + 1)
                          then fracEnd + 2 else fracEnd + 1
              in if charAt Char.isDigit (src, d)
                 then runEnd Char.isDigit (src, d) else fracEnd
              end
            else fracEnd
      in
        if intEnd = i orelse expEnd = intEnd then NONE
        else SOME (String.substring (src, i, expEnd - i), expEnd)
      end

  val floatText = lexeme (scanner scanFloat) <?> "float"

  (* ---- character and string literals ---- *)

  fun simpleEscape c =
      case c of
          #"a" => SOME #"\a" | #"b" => SOME #"\b" | #"f" => SOME #"\f"
        | #"n" => SOME #"\n" | #"r" => SOME #"\r" | #"t" => SOME #"\t"
        | #"v" => SOME #"\v" | #"\\" => SOME #"\\" | #"\"" => SOME #"\""
        | #"'" => SOME #"'"
        | _ => NONE

  fun charCode (n : IntInf.int) =
      if n <= 255 then return (Char.chr (IntInf.toInt n))
      else fail "character code out of range"

  (* what may follow a backslash *)
  val escapeCode =
      (satMap simpleEscape
       <|> (char #"^" >>
            (satMap (fn c => if #"@" <= c andalso c <= #"_"
                             then SOME (Char.chr (Char.ord c - 64)) else NONE)
             <?> "control character"))
       <|> (scanner (scanBase (10, Char.isDigit)) >>= charCode)
       <|> (char #"x" >> (hexadecimal >>= charCode))
       <|> (char #"o" >> (octal >>= charCode)))
      <?> "escape code"

  fun plainChar quoteChar =
      sat (fn c => c <> quoteChar andalso c <> #"\\" andalso Char.ord c > 26)

  val charLiteral =
      lexeme
        (char #"'" >>
         ((plainChar #"'" <|> (char #"\\" >> escapeCode))
          <?> "literal character")
         <* (char #"'" <?> "end of character"))
      <?> "character"

  val stringLiteral =
      let
        val gapOrEscape =
            ((char #"&" >> return NONE)
             <|> (takeWhile1 Char.isSpace >>
                  (char #"\\" <?> "end of string gap") >> return NONE)
             <|> (SOME <$> escapeCode))
            <?> "escape code"
        val piece =
            (SOME <$> plainChar #"\"") <|> (char #"\\" >> gapOrEscape)
      in
        lexeme
          (char #"\"" >>
           (many piece >>= (fn pieces =>
              (char #"\"" <?> "end of string") >>
              return (String.implode (List.mapPartial (fn c => c) pieces)))))
        <?> "literal string"
      end

  (* ---- punctuation ---- *)

  fun parens p   = between (symbol "(") (symbol ")") p
  fun braces p   = between (symbol "{") (symbol "}") p
  fun angles p   = between (symbol "<") (symbol ">") p
  fun brackets p = between (symbol "[") (symbol "]") p
  val semi  = symbol ";"
  val comma = symbol ","
  val colon = symbol ":"
  val dot   = symbol "."
  fun semiSep p   = sepBy p semi
  fun semiSep1 p  = sepBy1 p semi
  fun commaSep p  = sepBy p comma
  fun commaSep1 p = sepBy1 p comma
end
