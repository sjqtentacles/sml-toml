(* tokenstream.sml

   A reusable STREAM instance over a list of arbitrary items (tokens). This is
   the "polymorphic payoff": the same parser-combinator core that runs over
   characters also runs over a token stream produced by a separate lexer.

   `ListStream` is a functor over the item type and a `show` function. The
   position is purely an index: `off`/`col` advance by one per item consumed and
   `line` stays 1 (a token vector has no inherent line structure; a real lexer
   can attach source spans to the tokens themselves if needed). *)

signature LIST_STREAM =
sig
  include STREAM

  (* A cursor at the start of a list of items (index 0). *)
  val fromList : item list -> stream

  (* The items that have not been read yet. *)
  val remaining : stream -> item list
end

functor ListStream (type t val show : t -> string) :> LIST_STREAM
  where type item = t
  and   type stream = { toks : t list, idx : int } =
struct
  type item = t
  type pos = { line : int, col : int, off : int }
  type stream = { toks : t list, idx : int }

  fun fromList ts : stream = { toks = ts, idx = 0 }

  fun remaining ({ toks, ... } : stream) = toks

  fun uncons ({ toks, idx } : stream) =
      (case toks of
           [] => NONE
         | x :: rest => SOME (x, { toks = rest, idx = idx + 1 }))

  fun pos ({ idx, ... } : stream) =
      { line = 1, col = idx + 1, off = idx }

  fun showItem x = show x

  fun showPos ({ off, ... } : pos) = "token " ^ Int.toString off
end
