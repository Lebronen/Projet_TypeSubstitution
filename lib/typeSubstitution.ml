module SubstitutionMap = Map.Make(Identifier)

type t = Type.t SubstitutionMap.t

let rec apply tm ty = 
  match ty with
  |Type.Var id -> (
    match SubstitutionMap.find_opt id tm with
    |Some ty' -> apply tm ty'
    |None -> ty
  )
  |Type.Product (ty1, ty2) -> Type.Product (apply tm ty1, apply tm ty2)
  |Type.Arrow (ty1, ty2) -> Type.Arrow (apply tm ty1, apply tm ty2)
  |_ -> ty
  

let compose ty _ = ty