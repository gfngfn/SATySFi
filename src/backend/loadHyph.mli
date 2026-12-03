
open MyUtil
open CharBasis
open ConfigError

type t

type answer =
  | Single    of uchar_segment list
  | Fractions of (uchar_segment list) list

val empty : t

val main : abs_path -> (t, config_error) result

val lookup : int -> int -> t -> uchar_segment list -> answer
