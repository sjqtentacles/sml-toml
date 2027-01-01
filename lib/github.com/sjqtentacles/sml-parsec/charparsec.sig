(* charparsec.sig

   The character-level parser interface: the full generic PARSEC core
   instantiated at `CharStream`, plus character-specific primitives and a
   `runParser` that accepts a plain `string`.

   This is the interface most consumers want. Build grammars from `char`,
   `string`, `digit`, `integer`, ... and the combinators inherited from PARSEC
   (`>>=`, `<|>`, `many`, `chainl1`, `between`, ...).

   The core is brought in by `include PARSEC_CORE`, so every combinator of the
   generic signature is available here under the same name and type, with
   `item = char` and `stream = CharStream.stream`. *)

signature CHAR_PARSEC =
sig
  (* ---- core (inherited from PARSEC) ---------------------------------- *)
  include PARSEC_CORE
    where type item = char
    where type stream = CharStream.stream

  (* Run a parser over a whole string. Does NOT require consuming all input;
     combine with `eof` for that guarantee. *)
  val runParser : 'a parser -> string -> 'a result

  (* As `runParser`, but positions start at the given `pos` instead of line 1,
     column 1, offset 0 (see `CharStream.fromStringAt`: `#off` is the index in
     the string where reading starts). For parsing a fragment of a larger
     document and reporting errors in the document's coordinates. *)
  val runParserAt : pos -> 'a parser -> string -> 'a result

  (* As `runParser`, but also return the cursor after the parse. Its `#pos` is
     the position reached; `CharStream.remaining` gives the unread text. *)
  val runParserRest : 'a parser -> string -> ('a * stream) result

  (* A multi-line rendering of an error against the text it came from:

       input.sml:2:9: expected digit
         2 | val x = ;
           |         ^

     The first line is "<file>:<line>:<col>: <errorMessage>" (without the
     "<file>:" part when `file` is NONE). The source line is found from the
     error's offset in `source`; the caret line repeats the tabs of the source
     line so the caret stays aligned at any tab width. No trailing newline.

     `source` must be the text the error came from (the header prints the
     error's own line and column, the caret is placed by its offset). The
     caret is placed by characters of the `string`, i.e. bytes: multi-byte
     UTF-8 before the error moves it right by the extra bytes. *)
  val errorPretty : { file : string option, source : string } -> error -> string

  (* ---- character primitives ------------------------------------------ *)
  val anyChar : char parser
  val char    : char -> char parser
  (* Match an exact string. Atomic: on a partial match it fails WITHOUT
     consuming input, so a surrounding `<|>` can still try alternatives. *)
  val string  : string -> string parser
  val oneOf   : string -> char parser
  val noneOf  : string -> char parser
  val digit   : char parser
  val letter  : char parser
  val spaces  : unit parser

  (* Single-character classes, labelled as in Text.Parsec.Char. The classes
     are the Basis `Char.is*` predicates (ASCII). *)
  val space    : char parser   (* Char.isSpace;    "space"              *)
  val newline  : char parser   (* #"\n";           "lf new-line"        *)
  val tab      : char parser   (* #"\t";           "tab"                *)
  val upper    : char parser   (* Char.isUpper;    "uppercase letter"   *)
  val lower    : char parser   (* Char.isLower;    "lowercase letter"   *)
  val alphaNum : char parser   (* Char.isAlphaNum; "letter or digit"    *)
  val hexDigit : char parser   (* Char.isHexDigit; "hexadecimal digit"  *)
  val octDigit : char parser   (* #"0" .. #"7";    "octal digit"        *)
  (* "\r\n", returning #"\n". Atomic: a lone "\r" fails without consuming. *)
  val crlf      : char parser  (* "crlf new-line" *)
  (* `newline` or `crlf`, returning #"\n". *)
  val endOfLine : char parser  (* "new-line" *)

  (* As `string`, ignoring ASCII case. Returns the text as it appears in the
     input. Atomic, and a mismatch is reported at the start of the literal. *)
  val stringCI : string -> string parser

  (* Scanners that work on the source string by index and return one
     substring rather than a list of characters.
       takeWhile p   the longest (possibly empty) run of characters
                     satisfying `p`; never fails
       takeWhile1 p  the same, but fails without consuming (with an empty
                     expected set: add a label) when the run is empty
       skipWhile p   skip the run and return unit; never fails *)
  val takeWhile  : (char -> bool) -> string parser
  val takeWhile1 : (char -> bool) -> string parser
  val skipWhile  : (char -> bool) -> unit parser

  (* Lexeme helper: parse `p` then skip trailing whitespace. *)
  val lexeme  : 'a parser -> 'a parser
  (* Deprecated alias for `lexeme`, kept for backward compatibility. *)
  val token   : 'a parser -> 'a parser

  (* ---- lexer / token kit --------------------------------------------- *)
  (* Match a literal string then skip trailing whitespace. *)
  val symbol  : string -> string parser
  (* Run `p` between matching brackets (each eats trailing whitespace). *)
  val parens   : 'a parser -> 'a parser
  val brackets : 'a parser -> 'a parser
  val braces   : 'a parser -> 'a parser
  (* `identifier isFirst isRest`: one `isFirst` char then zero or more `isRest`
     chars, returned as a string, skipping trailing whitespace. *)
  val identifier : (char -> bool) -> (char -> bool) -> string parser
  (* A keyword: the exact word, NOT followed by an alphanumeric char, then
     trailing whitespace. Rejects e.g. `lettuce` for keyword `let`. Only
     `Char.isAlphaNum` is checked, so `keyword "let"` accepts the start of
     `let_x`; `TokenParserFn`'s `reserved` uses the language's own identifier
     characters instead. *)
  val keyword : string -> unit parser
  (* Separated lists with the usual punctuation, each skipping whitespace. *)
  val commaSep  : 'a parser -> 'a list parser
  val commaSep1 : 'a parser -> 'a list parser
  val semiSep   : 'a parser -> 'a list parser
  val semiSep1  : 'a parser -> 'a list parser

  (* Parse a (possibly signed) arbitrary-precision integer. Never overflows and
     parses identically under MLton and Poly/ML -- prefer this for any input
     that may exceed the host `Int` range. *)
  val integerInf : IntInf.int parser
  (* Parse a (possibly signed) machine-`int` integer. Convenience over
     `integerInf`; its range is the host compiler's `Int`, so an out-of-range
     literal fails the parse (returns `Err`) rather than raising `Overflow`.
     Both integer parsers read their own leading `-` or `~`, which matters
     next to a `Prefix` minus in an expression table: in "--5" the table's
     operator takes the first minus and the literal the second, while
     "- - 5" needs two prefix operators. *)
  val integer : int parser

  (* Full-input parse driver: skip leading whitespace, run `p`, require eof.
     Unlike `runParser` (which permits trailing input), this fails if any
     unconsumed input remains. *)
  val parse : 'a parser -> string -> 'a result
end
