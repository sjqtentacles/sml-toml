(* parsec.sig

   Applicative/monadic parser combinators for Standard ML, generic over an
   input STREAM. A `'a parser` consumes a prefix of a stream and either succeeds
   with a value of type `'a` (and a new stream position) or fails with an
   `error` describing where and what was expected.

   This signature is the result of `ParsecFn (S : STREAM)` and contains only the
   stream-agnostic core: sequencing, choice, repetition, and the two primitives
   `anyItem` and `sat` that read a single item via `S.uncons`. Character-level
   helpers (`char`, `string`, `digit`, `integer`, ...) live in `CharParsec`,
   which is built on `ParsecFn (CharStream)`.

   Choice (`<|>`) is *ordered* and does not backtrack once the left-hand parser
   has consumed input: `p <|> q` tries `q` only if `p` failed without consuming
   anything. Wrap a parser in `try` to make its failure non-consuming so that
   `<|>` can recover from it. This is the standard parsec semantics and is what
   makes error messages precise.

   The operator-named values below are exported as ordinary identifiers; a
   consumer must declare their `infix` status before using them in infix
   position (see the README), exactly as the implementation does internally.

   The signature is split in two so that CHAR_PARSEC can `include` the shared
   part instead of repeating it: PARSEC_CORE is everything except the drivers
   that take a `stream` argument, and PARSEC adds those. *)

signature PARSEC_CORE =
sig
  (* The input stream and its element type, fixed by the STREAM argument. *)
  type stream
  type item

  (* A source position: 1-based line and column, plus a 0-based offset. This is
     a concrete record shared by every stream instance (see STREAM). *)
  type pos = { line : int, col : int, off : int }

  (* What went wrong, and where. `expected` lists the labels/terminals the
     parser was hoping to see at `pos`; `msg` is an optional override message
     (e.g. from `fail`). *)
  type error = { pos : pos, expected : string list, msg : string option }

  type 'a parser

  datatype 'a result = Ok of 'a | Err of error

  (* Render an error as a one-line human-readable string:
     "parse error at line L, column C: <errorMessage>". *)
  val errorToString : error -> string

  (* The part of `errorToString` after the location: the `msg` if there is
     one, else "expected a or b or c", else "unexpected input". Combine it
     with `showPos` to print locations the way the stream renders them (a
     `ListStream` position reads "token 3", not a line and column). *)
  val errorMessage : error -> string

  (* The STREAM's own renderings of a position and of an item, for building
     messages (e.g. `unexpected (showItem x)`). *)
  val showPos  : pos -> string
  val showItem : item -> string

  (* ---- core ----------------------------------------------------------- *)

  val return : 'a -> 'a parser            (* succeed without consuming      *)
  val fail   : string -> 'a parser        (* fail with a message            *)
  (* `unexpected what` = `fail ("unexpected " ^ what)`. *)
  val unexpected : string -> 'a parser
  val >>=    : 'a parser * ('a -> 'b parser) -> 'b parser   (* bind         *)
  val >>     : 'a parser * 'b parser -> 'b parser           (* sequence, keep 2nd *)
  val <*     : 'a parser * 'b parser -> 'a parser           (* sequence, keep 1st *)
  val <*>    : ('a -> 'b) parser * 'a parser -> 'b parser   (* applicative  *)
  val <$>    : ('a -> 'b) * 'a parser -> 'b parser          (* fmap         *)
  val <|>    : 'a parser * 'a parser -> 'a parser  (* ordered choice        *)
  val <?>    : 'a parser * string -> 'a parser     (* label for errors      *)

  (* ---- named aliases (zero-fixity ergonomics) ------------------------- *)
  (* Curried, prefix-named synonyms for the operators above, so a whole
     grammar can be written without declaring any `infix` fixities. *)
  val andThen  : 'a parser -> ('a -> 'b parser) -> 'b parser  (* = >>=     *)
  val seqRight : 'a parser -> 'b parser -> 'b parser          (* = >>      *)
  val seqLeft  : 'a parser -> 'b parser -> 'a parser          (* = <*      *)
  val ap       : ('a -> 'b) parser -> 'a parser -> 'b parser  (* = <*>     *)
  val map      : ('a -> 'b) -> 'a parser -> 'b parser         (* = <$>     *)
  val orElse   : 'a parser -> 'a parser -> 'a parser          (* = <|>     *)
  val label    : 'a parser -> string -> 'a parser             (* = <?>     *)

  (* Make a parser's failure non-consuming so `<|>` can recover. *)
  val try : 'a parser -> 'a parser

  (* ---- primitives ----------------------------------------------------- *)

  val anyItem : item parser                    (* any single item             *)
  val sat     : (item -> bool) -> item parser  (* an item matching a predicate *)
  val eof     : unit parser                     (* succeed only at end of input *)
  (* Read one item and convert it: `satMap f` succeeds with `v` when `f item`
     is `SOME v` and fails without consuming when it is `NONE`. Replaces the
     `sat isNum >>= (fn TNum n => return n | _ => fail ...)` idiom. *)
  val satMap  : (item -> 'a option) -> 'a parser

  (* The current position; never consumes, never fails. *)
  val getPosition : pos parser
  (* The remaining input; never consumes, never fails. *)
  val getInput    : stream parser
  (* A parser from a function on the stream itself. `primitive f` runs `f` on
     the remaining input: `SOME (v, rest)` succeeds with `v` and continues at
     `rest` (it counts as having consumed input exactly when `rest` is at a
     different offset), `NONE` fails without consuming and with an empty
     expected set, so attach a label with `<?>`. This is how scanners that
     work on the underlying sequence directly (`CharParsec.takeWhile`) are
     built. *)
  val primitive   : (stream -> ('a * stream) option) -> 'a parser

  (* ---- combinators ---------------------------------------------------- *)
  (* The repeating combinators always terminate: an iteration that succeeds
     without consuming any input ends the repetition and its value is dropped
     (for `manyTill`, which must reach its end parser, it is a failure). *)

  val many     : 'a parser -> 'a list parser    (* zero or more                *)
  val many1    : 'a parser -> 'a list parser    (* one or more                 *)
  val optional : 'a parser -> 'a option parser
  val option   : 'a -> 'a parser -> 'a parser   (* p, or a default if p fails  *)
  val choice   : 'a parser list -> 'a parser    (* first matching alternative  *)
  val count    : int -> 'a parser -> 'a list parser    (* exactly n times       *)
  val manyTill : 'a parser -> 'b parser -> 'a list parser (* until end matches  *)
  val notFollowedBy : 'a parser -> unit parser  (* succeeds iff p fails; never consumes *)
  val skipMany : 'a parser -> unit parser       (* zero or more, discard       *)
  val skipMany1: 'a parser -> unit parser       (* one or more, discard        *)
  val sepBy    : 'a parser -> 'b parser -> 'a list parser   (* p sep by sep    *)
  val sepBy1   : 'a parser -> 'b parser -> 'a list parser
  val endBy    : 'a parser -> 'b parser -> 'a list parser   (* p (p sep)* sep  *)
  val endBy1   : 'a parser -> 'b parser -> 'a list parser
  val sepEndBy : 'a parser -> 'b parser -> 'a list parser   (* sep optional at end *)
  val sepEndBy1: 'a parser -> 'b parser -> 'a list parser
  val between  : 'a parser -> 'b parser -> 'c parser -> 'c parser (* open close p*)

  (* Run `p` and return its value without consuming anything. A failure of
     `p` is passed through unchanged (it stays consuming if `p` consumed; wrap
     `p` in `try` to look ahead without committing). *)
  val lookAhead : 'a parser -> 'a parser
  (* `p`'s value with the positions before and after it: (value, start, end).
     `end` is the position of the first item NOT consumed by `p`. *)
  val spanned   : 'a parser -> ('a * pos * pos) parser
  (* Run `p` and discard its value. *)
  val void      : 'a parser -> unit parser
  (* Run the parsers in order and collect their values. *)
  val sequence  : 'a parser list -> 'a list parser
  (* Run `p` then `q` and combine the two values. *)
  val map2      : ('a * 'b -> 'c) -> 'a parser -> 'b parser -> 'c parser
  (* `many p` folded as it goes, without building the list:
     `foldMany f z p` = `List.foldl f z <$> many p`. *)
  val foldMany  : ('a * 'b -> 'b) -> 'b -> 'a parser -> 'b parser
  (* As `manyTill`, but `p` must match at least once before `end` is tried. *)
  val many1Till : 'a parser -> 'b parser -> 'a list parser
  (* Skip `p` until `end` matches and return `end`'s value. `end` is tried
     first at each step, as in `manyTill`. *)
  val skipManyTill : 'a parser -> 'b parser -> 'b parser
  (* `countRange (lo, hi) p`: `p` at least `lo` and at most `hi` times. After
     the first `lo` matches it behaves like `many` capped at `hi` (a failure
     that consumed input is still an error). Succeeds with [] when `hi < lo`
     or `hi <= 0`; a negative `lo` counts as 0. *)
  val countRange : int * int -> 'a parser -> 'a list parser

  (* ---- errors as values ------------------------------------------------ *)
  (* `region f p`: run `p`; if it fails, pass its error through `f` (to add
     context, replace the message, move the position, ...). *)
  val region : (error -> error) -> 'a parser -> 'a parser
  (* `observing p` never fails: it yields `Ok v` when `p` succeeds and
     `Err e` when `p` fails. In the `Err` case no input is consumed, even if
     `p` had consumed some before failing. *)
  val observing : 'a parser -> 'a result parser
  (* `withRecovery r p`: run `p`; if it fails with error `e`, rewind to where
     `p` started and run `r e` there instead. If the recovery parser fails
     too, the failure reported is `p`'s original one. *)
  val withRecovery : (error -> 'a parser) -> 'a parser -> 'a parser

  (* Left-associative chaining: parse `p (op p)*` and fold the `op`s left.
     The workhorse for left-associative infix expression grammars. *)
  val chainl1  : 'a parser -> ('a * 'a -> 'a) parser -> 'a parser
  (* Right-associative chaining: parse `p (op p)*` and fold the `op`s right. *)
  val chainr1  : 'a parser -> ('a * 'a -> 'a) parser -> 'a parser
  (* As chainl1/chainr1 but return the given default when `p` matches zero times. *)
  val chainl   : 'a parser -> ('a * 'a -> 'a) parser -> 'a -> 'a parser
  val chainr   : 'a parser -> ('a * 'a -> 'a) parser -> 'a -> 'a parser

  (* Defer construction of a parser until it is run. Essential for tying
     recursive grammar knots when the parser type is abstract: write
     `fun expr () = ... delay term ...` style definitions. *)
  val delay    : (unit -> 'a parser) -> 'a parser
  (* The fixed point of a parser transformer, for recursive grammars written
     as one expression: `fix (fn self => (char #"a" >> self) <|> return ())`.
     Like `delay`, `self` is only built when the parser runs, and the function
     is applied again each time `self` is entered, so anything it builds (an
     operator table, say) is rebuilt per level of recursion. *)
  val fix      : ('a parser -> 'a parser) -> 'a parser
end

signature PARSEC =
sig
  include PARSEC_CORE

  (* Run a parser over an entire stream. Note this does NOT require the parser
     to consume all input; combine with `eof` if you want that guarantee. *)
  val runParser : 'a parser -> stream -> 'a result

  (* As `runParser`, but also return the input left over after the parse. *)
  val runParserRest : 'a parser -> stream -> ('a * stream) result
end
