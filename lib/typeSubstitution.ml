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
  

let compose tm1 tm2 = SubstitutionMap.merge (fun _ ty2 ty1 ->
    match ty2, ty1 with
      |Some _, Some _ -> ty1
      |Some ty, None | None, Some ty -> Some (ty)
      |None, None -> None
      ) tm2 tm1
      |> SubstitutionMap.map (fun ty -> apply tm2 ty)

let empty = SubstitutionMap.empty

let singleton var_ty ty = SubstitutionMap.singleton var_ty ty

let of_seq s = SubstitutionMap.of_seq (List.to_seq s)

let find id env = SubstitutionMap.find_opt id env