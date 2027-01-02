open Anf
open Parser
open Typecheck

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

let fresh =
  let counter = ref 0 in
  fun () -> incr counter ; !counter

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

let build_rhs = function
  | CAtom a ->
      Atom a
  | CApp (f, args) ->
      App (as_var f, args)
  | CBinOp (op, a1, a2) ->
      BinOp (op, a1, a2)
  | CUOp (op, e) ->
      UOp (op, e)
  | CIf _ ->
      failwith "CIf handled hgierh up"

let rec build_cfg is params btag = function
  | Anf.Return (CIf (a, e1, e2)) ->
      let t1 = fresh () in
      let t2 = fresh () in
      let b =
        { block_params= params
        ; instrs= List.rev is
        ; termi= Branch (a, (t1, []), (t2, [])) }
      in
      ((btag, b) :: build_cfg [] [] t1 e1) @ build_cfg [] [] t2 e2
  | Anf.Return x ->
      let ins, termi =
        match x with
        | CAtom a ->
            ([], Return a)
        | CApp (f, args) ->
            ([], TailCall (f, args))
        | _ ->
            let t = {name= fresh_name (); ty= unit_t} in
            ([(t, build_rhs x)], Return (Var t))
      in
      [(btag, {block_params= params; instrs= List.rev (is @ ins); termi})]
  | _ ->
      raise NotImplemented

(* newblock_e1 = {[x]; []; }
   make block for e2



   Branch (a, (e1blocktag, []), (e2blocktag, []))   *)
