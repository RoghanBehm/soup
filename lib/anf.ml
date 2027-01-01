open Typecheck
open Parser
(* https://www.cs.tufts.edu/~nr/cs257/archive/cormac-flanagan/anormal.pdf *)
(* https://matt.might.net/articles/a-normalization/ *)

exception NormalisationError of string

exception NotImplemented

let fresh_name =
  let counter = ref 0 in
  fun () ->
    incr counter ;
    Printf.sprintf "$t%d" !counter

type var = {name: string; ty: monotype}

type atom = Int of int | Bool of bool | Unit | Var of var

type cexpr =
  | CAtom of atom
  | CApp of atom * atom list (* atom is func, atom list is list of args *)
  | CIf of atom * expr * expr
  | CBinOp of binop * atom * atom
  | CUOp of uop * atom

and func = {fn: var; params: var list; body: expr}

and expr = Return of cexpr | Let of var * cexpr * expr | Fun of func * expr

(* flatten curried args into a list *)
let rec spine args f =
  match f.expr with EApp (f, arg) -> spine (arg :: args) f | _ -> (f, args)

let rec normalise (e : typed_expr) : expr =
  normalise_cexpr (fun c -> Return c) e

and normalise_cexpr (wrap : cexpr -> expr) : typed_expr -> expr =
 fun {expr; ty} ->
  match expr with
  | EInt i ->
      wrap (CAtom (Int i))
  | EBool b ->
      wrap (CAtom (Bool b))
  | EVar n ->
      wrap (CAtom (Var {name= n; ty}))
  | EUnit ->
      wrap (CAtom Unit)
  | ELet (name, e1, e2) ->
      normalise_cexpr
        (fun c -> Let ({name; ty= e1.ty}, c, normalise_cexpr wrap e2))
        e1
  | EFun ({name; params; body}, e) ->
      let ty =
        List.fold_right (fun (_, p_ty) acc -> func_t p_ty acc) params body.ty
      in
      let params =
        List.map (fun (p_name, p_ty) -> {name= p_name; ty= p_ty}) params
      in
      Fun
        ({fn= {name; ty}; params; body= normalise body}, normalise_cexpr wrap e)
  | EApp (e1, e2) ->
      let f, args = spine [e2] e1 in
      normalise_atom
        (fun c -> normalise_atoms (fun d -> wrap (CApp (c, d))) args)
        f
  | EBinOp (op, e1, e2) ->
      normalise_atom
        (fun c -> normalise_atom (fun d -> wrap (CBinOp (op, c, d))) e2)
        e1
  | EUOp (op, e) ->
      normalise_atom (fun c -> wrap (CUOp (op, c))) e
  | EIf {cond= c; then_= t; else_= e} ->
      normalise_atom (fun c -> wrap (CIf (c, normalise t, normalise e))) c

and normalise_atom (wrap : atom -> expr) (e : typed_expr) : expr =
  normalise_cexpr
    (function
      | CAtom a ->
          wrap a
      | c ->
          let v = {name= fresh_name (); ty= e.ty} in
          Let (v, c, wrap (Var v)) )
    e

and normalise_atoms wrap = function
  | [] ->
      wrap []
      (* wrap is a closure, so on hitting empty list it'll have accumulated atoms to wrap *)
  | x :: xs ->
      normalise_atom (fun c -> normalise_atoms (fun d -> wrap (c :: d)) xs) x

(* pretty printing *)
let pp_atom fmt = function
  | Int i ->
      Format.pp_print_int fmt i
  | Bool b ->
      Format.pp_print_bool fmt b
  | Unit ->
      Format.pp_print_string fmt "()"
  | Var v ->
      Format.pp_print_string fmt v.name

let pp_commas pp =
  Format.pp_print_list ~pp_sep:(fun fmt () -> Format.fprintf fmt ", ") pp

let rec pp_cexpr fmt = function
  | CAtom a ->
      pp_atom fmt a
  | CApp (f, args) ->
      Format.fprintf fmt "%a(%a)" pp_atom f (pp_commas pp_atom) args
  | CBinOp (op, a, b) ->
      Format.fprintf fmt "%a %s %a" pp_atom a (string_of_binop op) pp_atom b
  | CUOp (op, a) ->
      Format.fprintf fmt "%s %a" (string_of_uop op) pp_atom a
  | CIf (c, t, e) ->
      Format.fprintf fmt
        "@[<v>if %a then@;<1 2>@[<v>%a@]@ else@;<1 2>@[<v>%a@]@]" pp_atom c
        pp_expr t pp_expr e

and pp_expr fmt = function
  | Return c ->
      Format.fprintf fmt "return %a" pp_cexpr c
  | Let (v, c, e) ->
      Format.fprintf fmt "let %s = %a in@ %a" v.name pp_cexpr c pp_expr e
  | Fun ({fn; params; body}, e) ->
      let pp_param fmt (p : var) = Format.pp_print_string fmt p.name in
      Format.fprintf fmt "fun %s(%a) =@;<1 2>@[<v>%a@]@ in@ %a" fn.name
        (pp_commas pp_param) params pp_expr body pp_expr e

let string_of_anf e = Format.asprintf "@[<v>%a@]" pp_expr e
