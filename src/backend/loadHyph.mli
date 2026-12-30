
open MyUtil
open CharBasis

type t

type answer =
  | Single    of uchar_segment list
  | Fractions of (uchar_segment list) list

type pattern

type exception_entry

val empty : t

val make_pattern : string -> (pattern, unit) result

val make_exception : string -> string list -> exception_entry

val construct : pattern list -> exception_entry list -> t

val lookup : int -> int -> t -> uchar_segment list -> answer
