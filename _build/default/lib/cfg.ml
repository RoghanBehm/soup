open Anf
open Parser

module BlockTag = struct
  type t = int

  let compare = Int.compare

  let hash = Hashtbl.hash

  let equal = Int.equal
end

module G = struct
  include Graph.Persistent.Digraph.ConcreteBidirectional (BlockTag)
end

module BlockMap = Map.Make (BlockTag)

type place = BlockTag.t * atom list

type rhs =
  | Atom of atom
  | App of var * atom list (* var is a closure *)
  | BinOp of binop * atom * atom
  | UOp of uop * atom
  | MakeClosure of string * atom list
  | EnvGrab of var * int

type terminator =
  | Jump of place (* one block + args *)
  | Branch of atom * place * place (* atom is cond *)
  | Return of atom
  | TailCall of atom * atom list (* control flow leaves current func *)

type block =
  { block_params: var list (* values passed in by jumps *)
  ; instrs: (var * rhs) list (* straight-line code *)
  ; termi: terminator }

type func = {params: var list; entry: BlockTag.t; blocks: block BlockMap.t}

type program = {funcs: func list; main: expr}
(* in a way, cfg nodes take the place of anf exprs (with a very different internal structure) *)

let as_var = function
  | Var v ->
      v
  | Int _ | Bool _ | Unit ->
      failwith "called something weird (not a function)"

let rec build_rhs = function
  | CAtom a ->
      Atom a
  | CApp (f, args) ->
      App (as_var f, args)
  | CBinOp (op, a1, a2) ->
      BinOp (op, a1, a2)
  | CUOp (op, e) ->
      UOp (op, e)
  | CIf _ ->
      failwith "If handled hgierh up"
