
let rec occurs id ty =
  match ty with
  | Type.Var id' -> id = id'
  | Type.Int -> false
  | Type.Product (ty1, ty2) -> occurs id ty1 || occurs id ty2
  | Type.Arrow (ty1, ty2) -> occurs id ty1 || occurs id ty2




let rec unify ty1 ty2 = 
  match ty1, ty2 with
  |Type.Int, Type.Int -> Some (TypeSubstitution.empty)
  |Type.Var id1, Type.Var id2  when id1 = id2 -> Some (TypeSubstitution.empty)
  |Type.Var id, t | t, Type.Var id -> 
    if occurs id t then None
    else Some (TypeSubstitution.singleton id t)
  |Type.Product(t1, t2), Type.Product(t1', t2')
  |Type.Arrow(t1,t2), Type.Arrow(t1', t2') -> (
    match unify t1 t1' with
    |Some s1 -> (
      match unify (TypeSubstitution.apply s1 t2) (TypeSubstitution.apply s1 t2') with
      |Some s2 -> Some (TypeSubstitution.compose s2 s1)
      |None -> None
    )
    |None -> None
    )
    |_, _ -> None
    