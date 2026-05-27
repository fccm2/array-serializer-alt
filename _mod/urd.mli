type t
type t1
type t2
module Srl : sig
  val srl : float array -> t
  val srl1 : float array -> t1
  val srl2 : float array -> t2
end
module Urd : sig
  val urd : t -> float array
  val urd1 : t1 -> float array
  val urd2 : t2 -> float array
end
module Bck : sig
  val bck : t -> string
  val bck1 : t1 -> string
  val bck2 : t2 -> string
end
module Rvt : sig
  val t_o_str : string -> t
  val t1_o_str: string -> t1
  val t2_o_str: string -> t2
end
module Rng : sig
  val rng : t -> float * float
  val rng1 : t1 -> float * float
  val rng2 : t2 -> float * float
end
