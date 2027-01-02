open Anf
module Arities = Map.Make (String)

let rec conv ar = function
  | Fun ({fn; params; body}, e) ->
      let ar = Arities.add fn.name (List.length params) ar in
      Fun ({fn; params; body= conv ar body}, conv ar e)
  | Return ce ->
      conv_cexpr (fun d -> Return d) ar ce
  | _ ->
      raise NotImplemented

and conv_cexpr wrap ar = function
  | CApp (Var a, xs) ->
      if List.length xs < Arities.find a.name ar then
        let g = {name= fresh_name (); ty= a.ty}
        and y = {name= fresh_name (); ty= a.ty} in
        Fun
          ( { fn= g
            ; params= [y]
            ; body=
                conv_cexpr (fun d -> Return d) ar (CApp (Var a, xs @ [Var y]))
            }
          , wrap (CAtom (Var g)) )
      else raise NotImplemented
  | _ ->
      raise NotImplemented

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
