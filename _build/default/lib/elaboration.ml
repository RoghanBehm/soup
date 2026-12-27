open Typecheck

exception N

let rec apply_sub sub = function
  | TVar idx ->
      Sub.find_opt idx sub
      |> Option.map (apply_sub sub)
      |> Option.value ~default:(TVar idx)
  | TCon (name, t) ->
      TCon (name, List.map (apply_sub sub) t)

let rec elaborate sub =
 fun {expr; ty= t} ->
  match expr with
  | EInt x ->
      (sub, {expr= EInt x; ty= int_t})
  | EBool b ->
      (sub, {expr= EBool b; ty= bool_t})
  | EVar v ->
      (sub, {expr= EVar v; ty= apply_sub sub t})
  | ELet (n, e1, e2) ->
      ( sub
      , { expr= ELet (n, snd (elaborate sub e1), snd (elaborate sub e2))
        ; ty= apply_sub sub t } )
  | EFun ({name; params; body}, e) ->
      ( sub
      , { expr=
            EFun
              ( { name
                ; params= List.map (Pair.map_snd (apply_sub sub)) params
                ; body= snd (elaborate sub body) }
              , snd (elaborate sub e) )
        ; ty= apply_sub sub t } )
      (*
         this feels a bit spooky, but its kinda cool and it typechecks :-)
         (i should definitely clean it up though)
      *)
  | EApp (f, arg) ->
      ( sub
      , { expr= EApp (snd (elaborate sub f), snd (elaborate sub arg))
        ; ty= apply_sub sub t } )
  | EBinOp (op, e1, e2) ->
      ( sub
      , { expr= EBinOp (op, snd (elaborate sub e1), snd (elaborate sub e2))
        ; ty= apply_sub sub t } )
  | EUOp (op, e) ->
      (sub, {expr= EUOp (op, snd (elaborate sub e)); ty= apply_sub sub t})
  | EIf {cond; then_; else_} ->
      ( sub
      , { expr=
            EIf
              { cond= snd (elaborate sub cond)
              ; then_= snd (elaborate sub then_)
              ; else_= snd (elaborate sub else_) }
        ; ty= apply_sub sub t } )
  | EUnit ->
      (sub, {expr= EUnit; ty= apply_sub sub t})
