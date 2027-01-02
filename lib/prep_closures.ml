open Anf
module Arities = Map.Make (String)

let rec exp ar = function
  | Fun ({fn; params; body}, e) ->
      let ar = Arities.add fn.name (List.length params) ar in
      Fun ({fn; params; body= exp ar body}, exp ar e)
  | Let (v, ce, e) ->
      exp_app (fun d -> Let (v, d, exp ar e)) ar ce
  | Return ce ->
      exp_app (fun d -> Return d) ar ce

and exp_app wrap ar = function
  | CApp (Var a, xs) as ce ->
      let given = List.length xs in
      let arity = Option.value (Arities.find_opt a.name ar) ~default:1 in
      if given = arity then wrap ce
      else if given < arity then
        let g = {name= fresh_name (); ty= a.ty}
        and y = {name= fresh_name (); ty= a.ty} in
        Fun
          ( { fn= g
            ; params= [y]
            ; body= exp_app (fun d -> Return d) ar (CApp (Var a, xs @ [Var y]))
            }
          , wrap (CAtom (Var g)) )
      else
        let t = {name= fresh_name (); ty= a.ty} in
        Let
          ( t
          , CApp (Var a, List.take arity xs)
          , exp_app wrap ar (CApp (Var t, List.drop arity xs)) )
  | CIf (a, e1, e2) ->
      wrap (CIf (a, exp ar e1, exp ar e2))
  | ce ->
      wrap ce

module FSet = Set.Make (struct
  type t = var

  let compare a b = String.compare a.name b.name
end)

let free_atom s = function Var v -> FSet.add v s | _ -> s

let free_atoms xs = List.fold_left free_atom FSet.empty xs

let rec free_cexpr s = function
  | CAtom a | CUOp (_, a) ->
      free_atom s a
  | CApp (f, args) ->
      FSet.union (free_atom s f) (free_atoms args)
  | CIf (a, e1, e2) ->
      FSet.union (free_atom s a) (FSet.union (free_expr s e1) (free_expr s e2))
  | CBinOp (_, a1, a2) ->
      FSet.union (free_atom s a1) (free_atom s a2)

and free_expr s = function
  | Return c ->
      free_cexpr s c
  | Let (v, c, e) ->
      FSet.union (free_cexpr s c) (FSet.remove v (free_expr FSet.empty e))
  | Fun (f, e) ->
      FSet.union s
        (FSet.union (free_func f) (FSet.remove f.fn (free_expr FSet.empty e)))

and free_func f =
  FSet.diff (free_expr FSet.empty f.body) (FSet.of_list (f.fn :: f.params))
