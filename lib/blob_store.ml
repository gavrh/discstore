module type S = sig
  type t

  val create : string -> t
  val put : t -> name:string -> data:string -> (string, string) result
  val get : t -> location:string -> (string, string) result
  val delete : t -> location:string -> (unit, string) result
  val exists : t -> location:string -> bool
  val list : t -> (string * string) list
end
