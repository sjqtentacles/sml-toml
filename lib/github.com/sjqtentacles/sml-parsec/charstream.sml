(* charstream.sml

   A STREAM instance over an immutable string, with line/column/offset tracking.
   This is where the character-specific position bookkeeping lives (the `bump`
   logic that used to sit in the monolithic parser).

   `CharStream.stream` pairs the whole source string with the current cursor
   position. `uncons` reads the character at the current offset and returns a new
   stream whose position has advanced over it. `fromString` builds an initial
   stream at line 1, column 1, offset 0. *)

signature CHAR_STREAM =
sig
  include STREAM

  (* Line 1, column 1, offset 0. *)
  val startPos : pos

  (* A cursor at the start of a string. *)
  val fromString : string -> stream

  (* A cursor into a string at a given position. `#off` is the index of the
     next character to read (clamped to 0 .. size); `#line` and `#col` are
     taken as given, so a fragment cut out of a larger file can report
     positions in that file: `fromStringAt { line = 10, col = 5, off = 0 }`. *)
  val fromStringAt : pos -> string -> stream

  (* Move the cursor forward over `n` characters (fewer if the input ends
     first; not at all if `n <= 0`), keeping line and column up to date. *)
  val advance : int -> stream -> stream

  (* The input that has not been read yet. *)
  val remaining : stream -> string
end

structure CharStream :> CHAR_STREAM
  where type item = char
  and   type stream = { src : string, pos : { line : int, col : int, off : int } } =
struct
  (* NOTE: `stream` is exposed concretely above so that CharParsec can build an
     initial stream from a string (via the record literal / fromString). *)
  type item = char
  type pos = { line : int, col : int, off : int }
  type stream = { src : string, pos : pos }

  val startPos : pos = { line = 1, col = 1, off = 0 }

  fun fromString s : stream = { src = s, pos = startPos }

  (* advance a position over a single character *)
  fun bump ({ line, col, off } : pos) c =
      if c = #"\n" then { line = line + 1, col = 1, off = off + 1 }
      else { line = line, col = col + 1, off = off + 1 }

  fun uncons ({ src, pos } : stream) =
      let val off = #off pos
      in if off < String.size src
         then let val c = String.sub (src, off)
              in SOME (c, { src = src, pos = bump pos c }) end
         else NONE
      end

  fun pos ({ pos = p, ... } : stream) = p

  fun fromStringAt ({ line, col, off } : pos) s : stream =
      let val n = String.size s
          val off' = if off < 0 then 0 else if off > n then n else off
      in { src = s, pos = { line = line, col = col, off = off' } } end

  fun advance n ({ src, pos = { line, col, off } } : stream) : stream =
      let
        val size = String.size src
        val stop = if n <= 0 then off
                   else if n >= size - off then size
                   else off + n
        fun go (i, line, col) =
            if i >= stop then { line = line, col = col, off = i }
            else if String.sub (src, i) = #"\n" then go (i + 1, line + 1, 1)
            else go (i + 1, line, col + 1)
      in { src = src, pos = go (off, line, col) } end

  fun remaining ({ src, pos = { off, ... } } : stream) =
      if off >= String.size src then ""
      else String.extract (src, off, NONE)

  fun showItem c = "'" ^ String.str c ^ "'"

  fun showPos ({ line, col, ... } : pos) =
      "line " ^ Int.toString line ^ ", column " ^ Int.toString col
end
