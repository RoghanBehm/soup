open Typecheck
open Parser
(* https://www.cs.tufts.edu/~nr/cs257/archive/cormac-flanagan/anormal.pdf *)
(* https://matt.might.net/articles/a-normalization/ *)

(*
    <aexp> ::= NUMBER | STRING | VAR | BOOLEAN | PRIMOP
            |  (lambda (VAR ...) <exp>)

    <cexp> ::= (<aexp> <aexp> ...)
            |  (if <aexp> <exp> <exp>)

    <exp>  ::= (let ([VAR <cexp>]) <exp>)
            |  <cexp>
            |  <aexp>

   *)

exception NormalisationError of string

exception NotImplemented

type var = {name: string; ty: monotype}

type atom = Int of int | Bool of bool | Unit | Var of var

type cexpr =
  | CAtom of atom
  | CApp of atom * atom list
  | CIf of atom * expr * expr
  | CBinOp of binop * atom * atom
  | CUOp of uop * atom

and func = {fn: var; params: var list; body: expr}

and expr = Return of cexpr | Let of var * cexpr * expr | Fun of func * expr

let rec normalise_cexpr (wrap : cexpr -> expr) : typed_expr -> expr =
 fun {expr; ty= t} ->
  match expr with
  | EInt i ->
      wrap (CAtom (Int i))
  | EBool b ->
      wrap (CAtom (Bool b))
  | EVar n ->
      wrap (CAtom (Var {name= n; ty= t}))
  | ELet (name, e1, e2) ->
      normalise_cexpr (fun c -> Let ({name; ty= e1.ty}, c, normalise e2)) e1
  | EFun ({name; params; body}, e) ->
      let fn_ty =
        List.fold_right (fun (_, p_ty) acc -> func_t p_ty acc) params body.ty
      in
      let params =
        List.map (fun (p_name, p_ty) -> {name= p_name; ty= p_ty}) params
      in
      Fun ({fn= {name; ty= fn_ty}; params; body= normalise body}, normalise e)
  | EApp (e1, e2) ->
      (* i need to do a commutative thing, like if e1 is a Let,
                        i wrap the App in a Let and call normalise on the Let *)
      raise NotImplemented
  | EBinOp (op, e1, e2) ->
      raise NotImplemented
  | EUOp (op, e) ->
      raise NotImplemented
  | EIf {cond= c; then_= t; else_= e} ->
      raise NotImplemented
  | EUnit ->
      wrap (CAtom Unit)

and normalise (e : typed_expr) : expr = normalise_cexpr (fun c -> Return c) e
