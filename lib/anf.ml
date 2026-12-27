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

type var = {name: string; ty: monotype}

type atom = Int of int | Bool of bool | Unit | Var of var

type cexpr =
  | CAtom of atom
  | CApp of atom * atom list
  | CIf of atom * expr * expr
  | CBinOp of binop * atom * atom
  | CUOp of uop * atom
  | CLambda of var list * expr

and func = {fn: var; params: var list; body: expr}

and expr = Return of cexpr | Let of var * cexpr * expr | LetFun of func * expr
