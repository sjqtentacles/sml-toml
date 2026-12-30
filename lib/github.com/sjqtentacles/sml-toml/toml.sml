(* toml.sml -- TOML AST + parser, built on the vendored sml-parsec. *)

structure Toml :> TOML =
struct
  datatype value =
      Str      of string
    | Int      of IntInf.int              (* TOML integers are 64-bit; arbitrary precision here *)
    | Float    of real
    | Bool     of bool
    | Datetime of string
    | Array    of value list
    | Table    of (string * value) list

  datatype ('ok, 'err) result = Ok of 'ok | Err of 'err

  (* Aliases captured before `open CharParsec` (which introduces its own
     `Ok`/`Err`) so `parse` can still build OUR result type. *)
  fun resOk x  = Ok x
  fun resErr e = Err e

  (* A document is parsed first into a flat list of directives, then folded
     into a nested `Table`. This two-phase design keeps the grammar simple and
     localizes the duplicate-key / table-merge semantics in one place. *)
  datatype directive =
      Pair   of string list * value   (* key path (dotted) = value          *)
    | Std    of string list           (* [a.b]   standard table header       *)
    | ArrTab of string list           (* [[a.b]] array-of-tables header      *)

  (* Raised during the fold phase with a human-readable message. Caught by
     `parse` and turned into an `Error`. *)
  exception Toml of string

  (* ---- decimal text <-> real -------------------------------------------

     Done exactly, on integers. `Real.fromString` and `Real.fmt` are not
     reliable across compilers: some versions are off by one unit in the last
     place on some literals, return half the value for text just below a
     power of two (2.220446049250313e-16), or raise Overflow on a huge
     exponent. *)

  (* r * 2^e by exact power-of-two steps. *)
  fun scale2 (r : real, e) =
    if e >= 32 then scale2 (r * 4294967296.0, e - 32)
    else if e >= 1 then scale2 (r * 2.0, e - 1)
    else if e <= ~32 then scale2 (r / 4294967296.0, e + 32)
    else if e <= ~1 then scale2 (r / 2.0, e + 1)
    else r

  fun shiftLeft (n : IntInf.int, k) = IntInf.<< (n, Word.fromInt k)

  (* n/d as an integer, ties to even, for n >= 0 and d > 0. *)
  fun divNearest (n : IntInf.int, d : IntInf.int) =
    let val (q, r) = IntInf.quotRem (n, d)
    in
      case IntInf.compare (2 * r, d) of
          LESS    => q
        | GREATER => q + 1
        | EQUAL   => q + IntInf.rem (q, 2)
    end

  (* The real nearest to n/d for n, d > 0, ties to even: take a quotient of at
     least 55 bits, fold a nonzero remainder into its lowest bit, and round once
     at the last bit a double can hold (2^-1074 or higher). *)
  fun ratioToReal (n : IntInf.int, d : IntInf.int) : real =
    let
      val k = 55 - (IntInf.log2 n - IntInf.log2 d)
      val (n, d) = if k >= 0 then (shiftLeft (n, k), d) else (n, shiftLeft (d, ~k))
      val (q, r) = IntInf.quotRem (n, d)
      val q = if r = 0 then q else IntInf.orb (q, 1)
      val last = Int.max (IntInf.log2 q - 52 - k, ~1074)
      val drop = last + k
    in
      if last > 971 then Real.posInf
      else if drop > 64 then 0.0
      else scale2 (Real.fromLargeInt (divNearest (q, shiftLeft (1, drop))), last)
    end

  (* m * 10^e as a fraction. *)
  fun scale10 (m : IntInf.int, e) : IntInf.int * IntInf.int =
    if e >= 0 then (m * IntInf.pow (10, e), 1) else (m, IntInf.pow (10, ~e))

  (* The real nearest to `whole.frac * 10^exp` (all digits, `frac` may be
     empty); too large gives infinity, too small gives 0.0. *)
  fun decimalToReal (whole, frac, exp : IntInf.int) =
    let
      val digits =
        Substring.string (Substring.dropl (fn c => c = #"0")
                            (Substring.full (whole ^ frac)))
      val e = exp - IntInf.fromInt (size frac)
      (* the value lies in [10^(top-1), 10^top) *)
      val top = e + IntInf.fromInt (size digits)
    in
      if digits = "" orelse top < ~330 then 0.0
      else if top > 310 then Real.posInf
      else ratioToReal (scale10 (Option.valOf (IntInf.fromString digits),
                                 IntInf.toInt e))
    end

  (* The fewest significant digits (17 always do) that read back to exactly
     `r`, a positive finite real, and the decimal exponent of the first one. *)
  fun shortestDigits r =
    let
      val {man, exp} = Real.toManExp r
      (* a whole number, so TO_ZERO is exact; TO_NEAREST is not on every
         Poly/ML (4503599627370497.0 gives ...498) *)
      val m = Real.toLargeInt IEEEReal.TO_ZERO (scale2 (man, 53))
      val e = exp - 53
      val (n, d) = if e >= 0 then (shiftLeft (m, e), 1) else (m, shiftLeft (1, ~e))
      (* r >= 10^k ? *)
      fun atLeast k =
        let val (p, q) = scale10 (1, k) in n * q >= p * d end
      fun settle k = if not (atLeast k) then settle (k - 1)
                     else if atLeast (k + 1) then settle (k + 1)
                     else k
      val k = settle ((IntInf.log2 n - IntInf.log2 d) * 30103 div 100000)
      fun search count =
        let
          val (p, q) = scale10 (1, count - 1 - k)
          val ds = divNearest (n * p, d * q)
        in
          if count >= 17
             orelse Real.== (ratioToReal (scale10 (ds, k - count + 1)), r)
          then (IntInf.toString ds, count) else search (count + 1)
        end
      val (ds, count) = search 1
      fun strip s = if size s > 1 andalso String.isSuffix "0" s
                    then strip (String.substring (s, 0, size s - 1)) else s
    in
      (* rounding may carry into one more digit: 9.99 -> 10.0 *)
      (strip ds, k + size ds - count)
    end

  local
    open CharParsec
    infix 1 >>= >>
    infix 1 <*
    infix 4 <*> <$>
    infixr 1 <|>
    infix 0 <?>

    (* ---- table assembly (pure; no parsing) ----------------------------- *)

    (* While a table is being assembled each node records how it came to
       exist, because that decides whether a later line may still add to it.
       `toValue` drops the tags at the end. *)
    datatype origin =
        Implicit                (* only named as a prefix of a header: [a.b] makes a *)
      | Header                  (* defined by its own header, or a [[...]] element   *)
      | Dotted                  (* created or extended by a dotted key               *)

    datatype node =
        Closed of value                             (* written as a value: final *)
      | Tbl    of origin * (string * node) list
      | ArrTbl of (string * node) list list         (* elements, latest first    *)

    fun toValue (Closed v)     = v
      | toValue (Tbl (_, kvs)) = tableValue kvs
      | toValue (ArrTbl ts)    = Array (List.rev (List.map tableValue ts))
    and tableValue kvs = Table (List.map (fn (k, n) => (k, toValue n)) kvs)

    (* Replace the node at `k` by `f (SOME node)`, or append `f NONE` when `k`
       is absent. Order is preserved. *)
    fun update (tbl, k, f) =
      let
        fun go [] = [(k, f NONE)]
          | go ((k', n) :: rest) =
              if k' = k then (k', f (SOME n)) :: rest else (k', n) :: go rest
      in
        go tbl
      end

    fun notATable (k, Table _) =
          raise Toml ("inline table cannot be extended: " ^ k)
      | notATable (k, _) = raise Toml ("key is not a table: " ^ k)

    (* Insert (path, v) into `tbl`, creating intermediate tables for dotted
       paths. Rejects redefining an existing leaf, shadowing a non-table with a
       dotted path, and reaching into a table that has its own header. *)
    fun insertPath (_, [], _) = raise Toml "empty key"
      | insertPath (tbl, [k], v) =
          update (tbl, k, fn NONE => Closed v
                           | SOME _ => raise Toml ("duplicate key: " ^ k))
      | insertPath (tbl, k :: ks, v) =
          update (tbl, k,
            fn NONE => Tbl (Dotted, insertPath ([], ks, v))
             | SOME (Tbl (Header, _)) =>
                 raise Toml ("table is already defined: " ^ k)
             | SOME (Tbl (_, t)) => Tbl (Dotted, insertPath (t, ks, v))
             | SOME (ArrTbl _) => raise Toml ("key is not a table: " ^ k)
             | SOME (Closed c) => notATable (k, c))

    fun foldPairs ps =
      tableValue
        (List.foldl (fn ((path, v), acc) => insertPath (acc, path, v)) [] ps)

    (* ---- whitespace & comments ---------------------------------------- *)

    (* Inline whitespace only: spaces and tabs, NOT newlines. Newlines are
       structural in TOML (they terminate key/value pairs and headers). *)
    val isBlank = fn c => c = #" " orelse c = #"\t"
    val blanks  = skipMany (sat isBlank)

    val comment = char #"#" >> skipMany (sat (fn c => c <> #"\n")) >> return ()

    (* Skip inline whitespace then an optional comment, staying on this line. *)
    val sp = blanks >> (comment <|> return ())

    (* A newline (LF or CRLF). *)
    val newline = (string "\r\n" >> return ()) <|> (char #"\n" >> return ())

    (* Skip any run of blank lines / comment-only lines / inter-line space. *)
    val skipLines =
      skipMany (sat isBlank <|> (char #"\n" >> return #"\n")
                <|> (char #"\r" >> return #"\r")
                <|> (char #"#" >> skipMany (sat (fn c => c <> #"\n")) >> return #"#"))

    (* lexeme: run p, then consume trailing inline whitespace + comment. Used
       for tokens that live within a single logical line. *)
    fun lex p = p <* sp

    (* ---- keys ---------------------------------------------------------- *)

    val isBareKey =
      fn c => Char.isAlphaNum c orelse c = #"_" orelse c = #"-"

    val bareKey = many1 (sat isBareKey) >>= (fn cs => return (implode cs))

    (* A single key component: a bare key, or a quoted (basic/literal) key. The
       quoted forms reuse the string parsers defined below via `delay`. *)
    fun keyComponent () =
      bareKey
      <|> delay basicStringRaw
      <|> delay literalStringRaw

    (* Dotted key path: key ( ws '.' ws key )*. Whitespace is allowed around
       the dots. Returns the path as a list of components. *)
    and dottedKey () =
      lex (delay keyComponent) >>= (fn k =>
        many (lex (char #".") >> lex (delay keyComponent)) >>= (fn ks =>
          return (k :: ks)))

    (* ---- strings ------------------------------------------------------- *)

    and hexDigit () = sat Char.isHexDigit

    and hexVal c =
      if c >= #"0" andalso c <= #"9" then ord c - ord #"0"
      else if c >= #"a" andalso c <= #"f" then ord c - ord #"a" + 10
      else ord c - ord #"A" + 10

    (* Encode a Unicode scalar value as UTF-8 (TOML documents are UTF-8). *)
    and utf8 code =
      if code < 0x80 then String.str (chr code)
      else if code < 0x800 then
        implode [ chr (0xC0 + (code div 0x40)),
                  chr (0x80 + (code mod 0x40)) ]
      else if code < 0x10000 then
        implode [ chr (0xE0 + (code div 0x1000)),
                  chr (0x80 + ((code div 0x40) mod 0x40)),
                  chr (0x80 + (code mod 0x40)) ]
      else
        implode [ chr (0xF0 + (code div 0x40000)),
                  chr (0x80 + ((code div 0x1000) mod 0x40)),
                  chr (0x80 + ((code div 0x40) mod 0x40)),
                  chr (0x80 + (code mod 0x40)) ]

    (* TOML allows only Unicode scalar values: no surrogates, nothing above
       10FFFF. The fold stops growing past that limit, so eight digits cannot
       overflow a 32-bit int. *)
    and uEscape n =
      count n (delay hexDigit) >>= (fn hs =>
        let
          val code =
            List.foldl (fn (c, acc) => if acc > 0x10FFFF then acc
                                       else acc * 16 + hexVal c) 0 hs
        in
          if code > 0x10FFFF orelse (code >= 0xD800 andalso code <= 0xDFFF)
          then fail "escape is not a Unicode scalar value"
          else return (utf8 code)
        end)

    and basicEscape () =
      char #"\\" >>
      ((char #"\"" >> return "\"")
       <|> (char #"\\" >> return "\\")
       <|> (char #"/"  >> return "/")
       <|> (char #"b"  >> return "\b")
       <|> (char #"f"  >> return "\f")
       <|> (char #"n"  >> return "\n")
       <|> (char #"r"  >> return "\r")
       <|> (char #"t"  >> return "\t")
       <|> (char #"u"  >> uEscape 4)
       <|> (char #"U"  >> uEscape 8)
       <?> "string escape")

    and basicChar () =
      (delay basicEscape)
      <|> (sat (fn c => c <> #"\"" andalso c <> #"\\" andalso c <> #"\n")
           >>= (fn c => return (str c)))

    (* Raw basic string (no whitespace skipping, no Str wrapper). *)
    and basicStringRaw () =
      char #"\"" >> many (delay basicChar) >>= (fn parts =>
      char #"\"" >> return (String.concat parts))

    (* Raw literal string: single quotes, no escapes at all. *)
    and literalStringRaw () =
      char #"'" >> many (sat (fn c => c <> #"'" andalso c <> #"\n")) >>= (fn cs =>
      char #"'" >> return (implode cs))

    (* ---- numbers ------------------------------------------------------- *)

    (* Optional leading sign as an SML-syntax prefix ("" or "~"). *)
    and sign () =
      (char #"+" >> return "")
      <|> (char #"-" >> return "~")
      <|> return ""

    (* A run of digits possibly separated by single underscores: 1_000 -> 1000.
       Underscores are stripped; we do not enforce that they sit between
       digits (the surrounding grammar already guarantees a leading digit). *)
    and digits () =
      digit >>= (fn d =>
        many (digit <|> (char #"_" >> delay (fn () => digit))) >>= (fn ds =>
          return (implode (d :: ds))))

    and fracPart () =
      char #"." >> (delay digits)

    and expPart () =
      oneOf "eE" >> (delay sign) >>= (fn sg =>
        (delay digits) >>= (fn ds =>
          return (sg ^ ds)))

    (* number := sign digits (frac exp? | exp)? ; frac/exp present => Float. *)
    and number () =
      (delay sign) >>= (fn sg =>
        (delay digits) >>= (fn ip =>
          (if size ip > 1 andalso String.sub (ip, 0) = #"0"
           then fail "leading zero in number" else return ()) >>
          optional (delay fracPart) >>= (fn fp =>
            optional (delay expPart) >>= (fn ep =>
              case (fp, ep) of
                  (NONE, NONE) =>
                    (* TOML integers are 64-bit; parse via `IntInf` (never
                       overflows) so a large valid integer is lossless and
                       identical on MLton (32-bit `int`) and Poly/ML (63-bit)
                       instead of raising `Overflow`. *)
                    (case IntInf.fromString (sg ^ ip) of
                         SOME n => return (Int n)
                       | NONE => fail "malformed integer")
                | _ =>
                    (case IntInf.fromString (Option.getOpt (ep, "0")) of
                         SOME e =>
                           let val r = decimalToReal (ip, Option.getOpt (fp, ""), e)
                           in return (Float (if sg = "~" then Real.~ r else r)) end
                       | NONE => fail "malformed float")))))

    (* ---- datetime (captured verbatim, not interpreted) ----------------- *)

    (* The RFC 3339 shapes TOML uses: date-time with or without an offset,
       date, and time. Only the shape is checked (month 13 passes), and the
       lexeme is captured as-is. A space separates date and time only when a
       time follows it. This is tried before plain numbers in `valueExpr`. *)
    and digitsN n = count n digit >>= (fn ds => return (implode ds))

    and timeLexeme () =
      digitsN 2 >>= (fn h => char #":" >> digitsN 2 >>= (fn m =>
      char #":" >> digitsN 2 >>= (fn s =>
      option "" (char #"." >> many1 digit >>= (fn f => return ("." ^ implode f)))
        >>= (fn f => return (h ^ ":" ^ m ^ ":" ^ s ^ f)))))

    and offsetLexeme () =
      (oneOf "Zz" >>= (fn c => return (str c)))
      <|> (oneOf "+-" >>= (fn c => digitsN 2 >>= (fn h =>
           char #":" >> digitsN 2 >>= (fn m =>
             return (str c ^ h ^ ":" ^ m)))))

    and dateLexeme () =
      digitsN 4 >>= (fn y => char #"-" >> digitsN 2 >>= (fn m =>
      char #"-" >> digitsN 2 >>= (fn d => return (y ^ "-" ^ m ^ "-" ^ d))))

    and datetimeLexeme () =
      (try (delay dateLexeme) >>= (fn d =>
         option "" (try (oneOf "Tt " >>= (fn sep =>
                         delay timeLexeme >>= (fn t =>
                         option "" (delay offsetLexeme) >>= (fn z =>
                           return (str sep ^ t ^ z))))))
           >>= (fn rest => return (d ^ rest))))
      <|> try (delay timeLexeme)

    and datetime () =
      delay datetimeLexeme >>= (fn s => return (Datetime s))

    (* ---- values -------------------------------------------------------- *)

    and boolean () =
      (string "true"  >> return (Bool true))
      <|> (string "false" >> return (Bool false))

    and stringValue () =
      (delay basicStringRaw   >>= (fn s => return (Str s)))
      <|> (delay literalStringRaw >>= (fn s => return (Str s)))

    and arrayValue () =
      (* Arrays may span lines and contain comments/blank lines between
         elements; `skipLines` soaks those up around brackets and commas. *)
      char #"[" >> skipLines >>
      sepEndBy (delay valueExpr <* skipLines) (char #"," >> skipLines) >>= (fn xs =>
      char #"]" >> return (Array xs))

    and inlineTable () =
      char #"{" >> blanks >>
      sepBy (delay inlinePair) (lex (char #",")) >>= (fn ps =>
      blanks >> char #"}" >>
        (* Inline tables are built by the same nesting logic as a document, so
           dotted keys inside `{ a.b = 1 }` produce nested tables. *)
        return (foldPairs ps))

    and inlinePair () =
      blanks >> (delay dottedKey) >>= (fn path =>
        lex (char #"=") >> (delay valueExpr <* blanks) >>= (fn v =>
          return (path, v)))

    (* A bare value (no surrounding whitespace handling beyond what each form
       needs). Order matters: datetime before number (both can start with
       digits); strings/bools/containers are unambiguous on their first char. *)
    and valueExpr () =
      blanks >>
      ((delay datetime)
       <|> (delay number)
       <|> (delay boolean)
       <|> (delay stringValue)
       <|> (delay arrayValue)
       <|> (delay inlineTable)
       <?> "value")

    (* ---- directives (one logical line each) ---------------------------- *)

    and stdHeader () =
      try (lex (char #"[") >> (delay dottedKey) >>= (fn path =>
           lex (char #"]") >> return (Std path)))

    and arrHeader () =
      try (lex (string "[[") >> (delay dottedKey) >>= (fn path =>
           lex (string "]]") >> return (ArrTab path)))

    and pairLine () =
      (delay dottedKey) >>= (fn path =>
        lex (char #"=") >> (delay valueExpr) >>= (fn v =>
          (sp >> return (Pair (path, v)))))

    and directive () =
      (delay arrHeader)        (* [[ before [ : longest match wins *)
      <|> (delay stdHeader)
      <|> (delay pairLine)

    val document =
      skipLines >>
      sepEndBy (directive ()) (many1 newline >> skipLines) >>= (fn ds =>
        skipLines >> eof >> return ds)

    (* ---- folding directives into a nested Table ------------------------ *)

    (* The document fold threads a root table plus the "current context" path
       (set by [a.b] / [[a.b]] headers). Standard headers create (once) a
       table at the path; array-of-tables headers append a fresh table to an
       array at the path and make it current. *)

    (* Follow a header path from `tbl` and update its last key with `f`. The
       keys before it may name tables of any origin (created as `Implicit` when
       absent) or an array of tables, whose LAST element is entered. *)
    fun atHeader (_, [], _) = raise Toml "empty header"
      | atHeader (tbl, [k], f) = update (tbl, k, f)
      | atHeader (tbl, k :: ks, f) =
          update (tbl, k,
            fn NONE => Tbl (Implicit, atHeader ([], ks, f))
             | SOME (Tbl (origin, t)) => Tbl (origin, atHeader (t, ks, f))
             | SOME (ArrTbl (last :: front)) =>
                 ArrTbl (atHeader (last, ks, f) :: front)
             | SOME (ArrTbl []) => raise Toml ("key is not a table: " ^ k)
             | SOME (Closed c) => notATable (k, c))

    (* [path]: a table may have one header, and that header may come after the
       headers of its sub-tables but not after a dotted key has defined it. *)
    fun defineStd (root, path) =
      let val k = List.last path
      in
        atHeader (root, path,
          fn NONE => Tbl (Header, [])
           | SOME (Tbl (Implicit, t)) => Tbl (Header, t)
           | SOME (Tbl _) => raise Toml ("table is already defined: " ^ k)
           | SOME (ArrTbl _) => raise Toml ("key is not a table: " ^ k)
           | SOME (Closed c) => notATable (k, c))
      end

    (* [[path]]: append a fresh table to the array of tables, creating it if
       needed. An array written as a value cannot be appended to. *)
    fun appendArrTab (root, path) =
      atHeader (root, path,
        fn NONE => ArrTbl [[]]
         | SOME (ArrTbl ts) => ArrTbl ([] :: ts)
         | SOME _ => raise Toml ("key is not an array of tables: "
                                 ^ List.last path))

    (* Insert a key/value `Pair` at `ctx ++ path` within `root`. `ctx` was
       created by the header that set it, so every step of it exists. *)
    fun insertAt (tbl, [], path, v) = insertPath (tbl, path, v)
      | insertAt (tbl, k :: ks, path, v) =
          update (tbl, k,
            fn SOME (Tbl (origin, t)) => Tbl (origin, insertAt (t, ks, path, v))
             | SOME (ArrTbl (last :: front)) =>
                 ArrTbl (insertAt (last, ks, path, v) :: front)
             | _ => raise Toml ("no such table: " ^ k))

    fun build ds =
      let
        fun step (Std path, (root, _)) = (defineStd (root, path), path)
          | step (ArrTab path, (root, _)) = (appendArrTab (root, path), path)
          | step (Pair (path, v), (root, ctx)) =
              (insertAt (root, ctx, path, v), ctx)
        val (root, _) = List.foldl step ([], []) ds
      in
        tableValue root
      end
  in
    fun parse input =
      (case runParser document input of
           CharParsec.Err e => resErr (errorToString e)
         | CharParsec.Ok ds => resOk (build ds))
      handle Toml msg => resErr msg

    (* Is the whole of `s` one date-time lexeme? (For the serializer.) *)
    fun isDatetime s =
      case runParser (delay datetimeLexeme <* eof) s of
          CharParsec.Ok _ => true
        | CharParsec.Err _ => false
  end

  (* ---- serialization (additive; the inverse of `parse`) ------------------

     A `value` is rendered back to TOML text. The root table's non-table pairs
     are emitted first as `key = value` lines (keys sorted ascending), then
     each nested table as a `[dotted.header]` section (also sorted), sections
     separated by a single blank line. Arrays — including arrays whose elements
     are tables — are rendered inline (`[1, 2]`, `[{ name = "a" }]`); the
     parser reads those back to the same AST, so round-trips hold without
     needing `[[array-of-tables]]` headers. Floats use the fewest digits that
     read back to the same real, always with a decimal point and a leading "-"
     (never SML's "~"), so both compilers emit byte-identical text. *)
  local
    fun isBare k =
      size k > 0 andalso
      List.all (fn c => Char.isAlphaNum c orelse c = #"_" orelse c = #"-")
               (explode k)

    fun hex4 n =
      let
        fun pad s = if size s >= 4 then s else pad ("0" ^ s)
      in pad (Int.fmt StringCvt.HEX n) end

    fun escChar c =
      case c of
          #"\"" => "\\\""
        | #"\\" => "\\\\"
        | #"\n" => "\\n"
        | #"\t" => "\\t"
        | #"\r" => "\\r"
        | #"\b" => "\\b"
        | #"\f" => "\\f"
        | _ => if Char.ord c < 0x20 orelse Char.ord c = 0x7F then "\\u" ^ hex4 (Char.ord c)
               else String.str c

    fun quoted s = "\"" ^ String.concat (List.map escChar (explode s)) ^ "\""

    fun keyStr k = if isBare k then k else quoted k

    fun pathStr ks = String.concatWith "." (List.map keyStr ks)

    (* Integer text with a leading "-" rather than SML's "~". *)
    fun intStr n =
      let val s = IntInf.toString n
      in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

    (* The shortest digits that read back to exactly `r` (17 always do), laid
       out as a plain decimal for exponents -5 to 15 and as `d.ddde[-]x`
       otherwise. Always a '.', and '-' not '~'; inf/nan handled explicitly. *)
    fun realStr r =
      if not (Real.isFinite r) then
        (if Real.isNan r then "nan" else if r < 0.0 then "-inf" else "inf")
      else if Real.== (r, 0.0) then
        (if Real.signBit r then "-0.0" else "0.0")
      else
        let
          val (digits, exp) = shortestDigits (Real.abs r)
          val n = size digits
          fun zeros k = StringCvt.padLeft #"0" k ""
          fun orZero "" = "0"
            | orZero s = s
          val body =
            if exp > 15 orelse exp < ~5 then
              String.substring (digits, 0, 1) ^ "."
              ^ orZero (String.extract (digits, 1, NONE))
              ^ "e" ^ (if exp < 0 then "-" else "") ^ Int.toString (Int.abs exp)
            else if exp < 0 then "0." ^ zeros (~exp - 1) ^ digits
            else if n <= exp + 1 then digits ^ zeros (exp + 1 - n) ^ ".0"
            else String.substring (digits, 0, exp + 1) ^ "."
                 ^ String.extract (digits, exp + 1, NONE)
        in
          (if r < 0.0 then "-" else "") ^ body
        end

    (* Stable ascending sort by key (small inputs; insertion sort). *)
    fun sortKvs kvs =
      let
        fun ins (kv, []) = [kv]
          | ins ((k, v), (k2, v2) :: rest) =
              if String.compare (k, k2) = GREATER
              then (k2, v2) :: ins ((k, v), rest)
              else (k, v) :: (k2, v2) :: rest
      in List.foldr (fn (kv, acc) => ins (kv, acc)) [] kvs end

    fun isTable (_, Table _) = true
      | isTable _ = false

    (* Inline rendering: scalars, arrays, and tables-inside-arrays. *)
    fun inline (Str s)      = quoted s
      | inline (Int n)      = intStr n
      | inline (Float r)    = realStr r
      | inline (Bool b)     = if b then "true" else "false"
      | inline (Datetime d) = if isDatetime d then d else quoted d
      | inline (Array xs)   = "[" ^ String.concatWith ", " (List.map inline xs) ^ "]"
      | inline (Table kvs)  =
          if null kvs then "{}"
          else "{ " ^ String.concatWith ", "
                        (List.map (fn (k, v) => keyStr k ^ " = " ^ inline v)
                                  (sortKvs kvs)) ^ " }"

    (* Lines for the body of the table at `path` (no header for this level):
       sorted scalar/array pairs, then a `[header]`-prefixed block per nested
       table, sections separated by a single blank line. *)
    fun bodyLines (path, kvs) =
      let
        val nonT = sortKvs (List.filter (fn p => not (isTable p)) kvs)
        val tbls = sortKvs (List.filter isTable kvs)
        val scalarSec = List.map (fn (k, v) => keyStr k ^ " = " ^ inline v) nonT
        val tableSecs =
          List.map (fn (k, Table sub) =>
                        ("[" ^ pathStr (path @ [k]) ^ "]") :: bodyLines (path @ [k], sub)
                     | _ => raise Toml "unreachable: non-table in table section")
                   tbls
        val secs = (if null scalarSec then [] else [scalarSec]) @ tableSecs
        fun join [] = []
          | join [s] = s
          | join (s :: rest) = s @ ("" :: join rest)
      in
        join secs
      end
  in
    fun toString (Table kvs) =
          (case bodyLines ([], kvs) of
               [] => ""
             | ls => String.concatWith "\n" ls ^ "\n")
      | toString v = inline v ^ "\n"

    val encode = toString
  end
end
