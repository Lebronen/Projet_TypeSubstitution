module SubstitutionMap : Map.S with type key = Identifier.t

type t = Type.t Map.Make(Identifier).t

val apply : t -> Type.t -> Type.t

(* compose s2 s1 : first s1, then s2 *)
val compose : t -> t -> t

val empty : t

val singleton : Identifier.t -> Type.t -> t

val of_seq : (Identifier.t * Type.t) list -> t

val find : Identifier.t -> t -> Type.t option
