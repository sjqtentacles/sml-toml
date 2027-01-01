(* exprfn.sml

   Implementation of EXPR_PARSER over an arbitrary PARSEC instance.

   For each precedence level we build a `level operand` parser from `operand`
   (the parser for everything binding more tightly, i.e. the previous level or
   the atomic term). A level first applies any prefix/postfix unary operators
   to a single operand, then combines such terms with the level's infix
   operators according to their associativity:

     - LeftAssoc  -> chainl1
     - RightAssoc -> chainr1
     - NonAssoc   -> at most one application (a op b, no chaining)

   Levels are processed highest-precedence-first, each wrapping the previous,
   so the tightest-binding operators sit closest to the atoms.

   `buildExpressionParserStrict` (at the end of the file) is the second
   builder; expr.sig describes how the two differ. *)

functor ExprParserFn (P : PARSEC) :> EXPR_PARSER
  where type 'a parser = 'a P.parser =
struct
  infix 1 >>= >>
  infix 1 <*
  infix 4 <*> <$>
  infixr 1 <|>

  open P

  type 'a parser = 'a P.parser

  datatype assoc = LeftAssoc | RightAssoc | NonAssoc

  datatype 'a operator =
      Infix of ('a * 'a -> 'a) parser * assoc
    | Prefix of ('a -> 'a) parser
    | Postfix of ('a -> 'a) parser

  (* Partition one precedence level's operators by kind/associativity. *)
  fun partition ops =
      let
        fun go ([], l, r, n, pre, post) = (l, r, n, pre, post)
          | go (Infix (p, LeftAssoc) :: rest, l, r, n, pre, post) =
              go (rest, p :: l, r, n, pre, post)
          | go (Infix (p, RightAssoc) :: rest, l, r, n, pre, post) =
              go (rest, l, p :: r, n, pre, post)
          | go (Infix (p, NonAssoc) :: rest, l, r, n, pre, post) =
              go (rest, l, r, p :: n, pre, post)
          | go (Prefix p :: rest, l, r, n, pre, post) =
              go (rest, l, r, n, p :: pre, post)
          | go (Postfix p :: rest, l, r, n, pre, post) =
              go (rest, l, r, n, pre, p :: post)
      in go (ops, [], [], [], [], []) end

  (* zero-or-one prefix op, then operand, then zero-or-one postfix op *)
  fun withUnary (preP, postP) operand =
      let
        val pre = (preP >>= (fn f => return f)) <|> return (fn x => x)
        val post = (postP >>= (fn f => return f)) <|> return (fn x => x)
      in
        pre >>= (fn f =>
          operand >>= (fn x =>
            post >>= (fn g =>
              return (g (f x)))))
      end

  fun buildLevel ops operand =
      let
        val (lefts, rights, nons, pres, posts) = partition ops
        val preP  = choice pres
        val postP = choice posts
        (* a term at this level: an operand wrapped by optional unary ops *)
        val term =
            if null pres andalso null posts
            then operand
            else withUnary (preP, postP) operand
        val leftOp  = choice lefts
        val rightOp = choice rights
        val nonOp   = choice nons
        (* combine terms with infix ops; left/right chaining, non-assoc once *)
        val withLeft  = if null lefts  then term else chainl1 term leftOp
        val combined1 = withLeft
        val withRight = if null rights then combined1 else chainr1 combined1 rightOp
        val combined2 = withRight
        val withNon =
            if null nons then combined2
            else combined2 >>= (fn x =>
                   (nonOp >>= (fn f => combined2 >>= (fn y => return (f (x, y)))))
                   <|> return x)
      in withNon end

  fun buildExpressionParser table term =
      List.foldl (fn (level, operand) => buildLevel level operand) term table

  (* ---- the strict builder (Text.Parsec.Expr's makeParser) ----

     The structure of `strictLevel`, its helper names and the wording of the
     ambiguity messages follow `makeParser` in Haskell's parsec package
     ((c) Daan Leijen 1999-2001, (c) Paolo Martini 2007; BSD-style licence).

     This core has no error hints, so an ambiguity cannot be reported the way
     Parsec does it (a soft failure that wins later by being furthest). Here
     the offending operator is consumed and the parse fails, which commits
     the failure; the error is reported at the operator. *)

  (* a parser that always fails, without a message, so it adds nothing to
     the errors of the alternatives around it *)
  fun never () = primitive (fn _ => NONE)

  fun anyOf [] = never ()
    | anyOf ps = choice ps

  (* `p`, failing (without consuming) if it succeeded without consuming:
     keeps the operator loops below from spinning in place *)
  fun progress p =
      getPosition >>= (fn a =>
        p >>= (fn x =>
          getPosition >>= (fn b =>
            if #off a = #off b then never () else return x)))

  fun strictLevel ops operand =
      let
        val (lefts, rights, nons, pres, posts) = partition ops
        (* `partition` collects in reverse; restore table order *)
        val lassocOp = anyOf (List.rev lefts)
        val rassocOp = anyOf (List.rev rights)
        val nassocOp = anyOf (List.rev nons)
        val prefixOp = anyOf (List.rev pres)
        val postfixOp = anyOf (List.rev posts)

        (* read the operator, then fail pointing back at it *)
        fun ambiguous name opp =
            getPosition >>= (fn start =>
              region (fn { pos = _, expected, msg } =>
                         { pos = start, expected = expected, msg = msg })
                     (opp >>= (fn _ =>
                        fail ("ambiguous use of a " ^ name
                              ^ " associative operator"))))
        fun ambiguousLeft () = ambiguous "left" lassocOp
        fun ambiguousRight () = ambiguous "right" rassocOp
        fun ambiguousNon () = ambiguous "non" nassocOp

        val termP =
            many prefixOp >>= (fn pre =>
              operand >>= (fn x =>
                many postfixOp >>= (fn post =>
                  return
                    (List.foldl (fn (g, v) => g v)
                                (List.foldr (fn (f, v) => f v) x pre)
                                post))))

        fun opAndTerm opp =
            progress (opp >>= (fn f => termP >>= (fn y => return (f, y))))

        fun rassocP x =
            opAndTerm rassocOp >>= (fn (f, y) =>
              rassocP1 y >>= (fn z => return (f (x, z))))
        and rassocP1 x =
            rassocP x <|> ambiguousLeft () <|> ambiguousNon () <|> return x

        fun lassocP x =
            opAndTerm lassocOp >>= (fn (f, y) => lassocP1 (f (x, y)))
        and lassocP1 x =
            lassocP x <|> ambiguousRight () <|> ambiguousNon () <|> return x

        fun nassocP x =
            opAndTerm nassocOp >>= (fn (f, y) =>
              ambiguousRight () <|> ambiguousLeft () <|> ambiguousNon ()
              <|> return (f (x, y)))
      in
        termP >>= (fn x =>
          rassocP x <|> lassocP x <|> nassocP x <|> return x)
      end

  fun buildExpressionParserStrict table term =
      List.foldl (fn (level, operand) => strictLevel level operand) term table
end
