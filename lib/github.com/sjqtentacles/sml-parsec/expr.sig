(* expr.sig

   A precedence-table driven expression-parser builder, generic over any
   PARSEC instance. Give it a table of operators grouped by precedence level
   and a parser for the atomic terms, and it returns a parser for the whole
   expression language.

   The outer list of the table is ordered HIGHEST precedence first (tightest
   binding), matching the Parsec convention: the first group binds more tightly
   than later groups.

   A group is meant to hold operators of ONE associativity. The two builders
   differ in what they do when that is not the case:

   - `buildExpressionParser` does not check. A group that mixes
     associativities is silently split into three sub-levels: its LeftAssoc
     operators bind tightest, then its RightAssoc ones, then its NonAssoc
     ones. With `-` LeftAssoc and `^` RightAssoc in one group, "2 - 3 ^ 2" is
     (2 - 3) ^ 2. A NonAssoc operator is applied at most once and a second
     one is left unread ("1 < 2 < 3" yields 1 < 2 and stops before "< 3").
     It reads at most one prefix and one postfix operator per operand, so
     "- - 5" is an error.

   - `buildExpressionParserStrict` follows Text.Parsec.Expr: within a group
     the first infix operator fixes the associativity, and meeting an
     operator of another associativity after it (or a second NonAssoc
     operator) is a parse error, "ambiguous use of a left associative
     operator" (or "right" / "non"). It reads any number of prefix and
     postfix operators per operand. *)

signature EXPR_PARSER =
sig
  type 'a parser

  datatype assoc = LeftAssoc | RightAssoc | NonAssoc

  datatype 'a operator =
      Infix of ('a * 'a -> 'a) parser * assoc
    | Prefix of ('a -> 'a) parser
    | Postfix of ('a -> 'a) parser

  (* buildExpressionParser table term : a parser for the expression grammar
     whose atoms are parsed by `term` and whose operators come from `table`
     (highest precedence first). *)
  val buildExpressionParser : 'a operator list list -> 'a parser -> 'a parser

  (* The same table and term, with the two differences described at the top
     of this file: ambiguous combinations of infix operators in one group are
     rejected, and unary operators may repeat. Prefix operators apply
     innermost-last ("- ! x" is neg (not x)) and postfix operators in reading
     order ("x ! ?" is q (bang x)); all prefix operators are applied before
     any postfix one. Within a group the right-associative operators are
     tried first, then the left-associative, then the non-associative ones
     (as in Parsec), each kind in table order.

     Unlike Parsec, an ambiguity is a committed failure: the offending
     operator has been consumed, so an enclosing `<|>` or closing delimiter
     does not get another go. It matters only when an operator of the group
     is also a delimiter around the expression (`<` and `>` as NonAssoc
     operators inside `between (sym "<") (sym ">")`): "<a < b>" is reported as
     an ambiguous use of `>`. *)
  val buildExpressionParserStrict :
      'a operator list list -> 'a parser -> 'a parser
end
