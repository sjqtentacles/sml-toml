(* tokenparser.sig

   A lexer kit generated from a language description, in the spirit of
   Text.Parsec.Token. `TokenParserFn (val def = ...)` takes the comment
   syntax, identifier and operator characters and reserved names of a
   language and returns parsers for its tokens. Every parser marked "lexeme"
   skips the white space AND comments that follow the token, so a grammar
   built from them never mentions white space, except once at the very start
   (`whiteSpace >> grammar <* eof`).

   The parsers are ordinary `CharParsec` parsers (`'a parser` is
   `'a CharParsec.parser`) and mix freely with its combinators and with
   `CharExpr`. Unlike `CharParsec.lexeme`/`symbol`/`keyword`, which skip
   `Char.isSpace` only, these know about comments and about the language's
   own identifier characters.

   A token parser that does not find its token fails having consumed nothing,
   so tokens can be alternatives of `<|>` without `try`. Two kinds of failure
   are committed (they have consumed input, and `<|>` does not go on to the
   next alternative), because in both the input is malformed whichever
   alternative is tried:

   - `charLiteral` and `stringLiteral` commit once their opening quote has
     been read: a bad escape or a missing closing quote is reported as such;
   - a block comment that is never closed. As every lexeme skips the comments
     after its token, ANY lexeme parser fails this way when its token is
     followed by an unterminated block comment ("foo {- oops"). *)

signature TOKEN_PARSER =
sig
  type 'a parser

  (* The description of a language's lexical syntax.

       lineComment     the text that starts a comment running to the end of
                       the line, e.g. "--" or "//"; "" for none
       blockComment    SOME (open, close), e.g. SOME ("/*", "*/"); NONE for
                       none. Where both comment markers match, the longer
                       one wins, so lineComment = "--" with
                       blockComment = SOME ("--[[", "]]") works
       nestedComments  whether block comments nest
       identStart      the first character of an identifier
       identLetter     the following characters of an identifier
       reserved        identifiers that are keywords, e.g. ["let", "in"]
       opLetter        the characters operators are made of
       reservedOps     operators that are punctuation, e.g. ["=", "->"]
       caseSensitive   false to match `reserved` names ignoring ASCII case *)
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

  (* The description this structure was built from. *)
  val def : languageDef

  (* ---- white space ---------------------------------------------------- *)

  (* Skip zero or more white-space characters (`Char.isSpace`) and comments.
     Fails only on a block comment that is never closed ("unterminated block
     comment", reported at the comment's opening delimiter). *)
  val whiteSpace : unit parser
  (* `lexeme p`: `p`, then `whiteSpace`. *)
  val lexeme : 'a parser -> 'a parser
  (* Lexeme: the exact text. No check on what follows it, so use `reserved`
     and `reservedOp` for keywords and operators. *)
  val symbol : string -> string parser

  (* ---- names and operators -------------------------------------------- *)

  (* Lexeme: an `identStart` character and any number of `identLetter`
     characters, unless that spells a reserved name ("unexpected reserved
     word ..."). *)
  val identifier : string parser
  (* Lexeme: exactly this name, not followed by an `identLetter` character:
     `reserved "let"` rejects both "lettuce" and "let_x" when `_` is an
     identifier character. Works for any name, listed in `reserved` or not. *)
  val reserved : string -> unit parser
  (* Lexeme: one or more `opLetter` characters, unless that spells a reserved
     operator ("unexpected reserved operator ..."). *)
  val operator : string parser
  (* Lexeme: exactly this operator, not followed by an `opLetter` character:
     `reservedOp "="` rejects "==". *)
  val reservedOp : string -> unit parser

  (* ---- numbers --------------------------------------------------------- *)
  (* Values are `IntInf.int`, so no literal overflows and both compilers
     agree. *)

  (* Not lexemes: one or more digits of the base, with no prefix and no
     sign. `hexadecimal` accepts both cases of a-f. *)
  val decimal     : IntInf.int parser
  val hexadecimal : IntInf.int parser
  val octal       : IntInf.int parser
  (* Lexeme: an unsigned number: "0x"/"0X" and hexadecimal digits, "0o"/"0O"
     and octal digits, or decimal digits. *)
  val natural : IntInf.int parser
  (* Lexeme: a `natural` with an optional `-` or `+` directly in front. *)
  val integer : IntInf.int parser
  (* Lexeme: an `integer` that must lie in the inclusive range, returned as
     an `int`. Outside the range (or outside the compiler's `int`) the parse
     fails with "integer literal out of range". With bounds inside 32 bits
     this accepts exactly the same input on MLton and Poly/ML, which
     `CharParsec.integer` does not. *)
  val intBounded : IntInf.int * IntInf.int -> int parser
  (* Lexeme: the text of an unsigned decimal floating-point literal: digits,
     then a fraction ("." digits), an exponent ("e"/"E", optional sign,
     digits), or both: "1.5", "2e10", "6.02E+23". A plain "42" is not a
     float. The text is returned unconverted (`Real.fromString` reads it). *)
  val floatText : string parser

  (* ---- character and string literals ----------------------------------- *)
  (* Escapes after a backslash, in both kinds of literal:
       \a \b \f \n \r \t \v \\ \" \'     the usual single characters
       \^@ .. \^_                        control characters 0 .. 31
       \65  \x41  \o101                  a character code in decimal,
                                         hexadecimal or octal (0 .. 255)
     A numeric escape takes EVERY digit that follows it (the Haskell rule), so
     "\0015" is the one character 15, not character 1 and a "5" as in SML's
     fixed three-digit form; `String.toString` output therefore reads back
     only when no digit follows a numeric escape. Write "\001\&5" to end the
     escape.
     String literals also accept \& (stands for nothing) and a gap
     (backslash, white space, backslash), which is skipped. Characters with a
     code of 26 or less must be written as escapes. *)

  (* Lexeme: one character between single quotes. *)
  val charLiteral : char parser
  (* Lexeme: characters between double quotes, with the escapes decoded. *)
  val stringLiteral : string parser

  (* ---- punctuation ------------------------------------------------------ *)

  val parens   : 'a parser -> 'a parser   (* ( p ) *)
  val braces   : 'a parser -> 'a parser   (* { p } *)
  val angles   : 'a parser -> 'a parser   (* < p > *)
  val brackets : 'a parser -> 'a parser   (* [ p ] *)
  val semi  : string parser               (* symbol ";" *)
  val comma : string parser               (* symbol "," *)
  val colon : string parser               (* symbol ":" *)
  val dot   : string parser               (* symbol "." *)
  val semiSep   : 'a parser -> 'a list parser
  val semiSep1  : 'a parser -> 'a list parser
  val commaSep  : 'a parser -> 'a list parser
  val commaSep1 : 'a parser -> 'a list parser
end
