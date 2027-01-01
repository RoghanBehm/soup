open Anf
module Arities = Map.Make (String)

let rec conv ar = function
  | Fun ({fn; params; body}, e) ->
      let ar = Arities.add fn.name (List.length params) ar in
      Fun ({fn; params; body= conv ar body}, conv ar e)
  | Return ce ->
      conv_app (fun d -> Return d) ar ce
  | _ ->
      raise NotImplemented

and conv_app wrap ar = function
  | CApp (Var a, xs) ->
      if List.length xs < Arities.find a.name ar then
        let g = {name= fresh_name (); ty= a.ty}
        and y = {name= fresh_name (); ty= a.ty} in
        Fun
          ( { fn= g
            ; params= [y]
            ; body= conv_app (fun d -> Return d) ar (CApp (Var a, xs @ [Var y]))
            }
          , wrap (CAtom (Var g)) )
      else raise NotImplemented
  | _ ->
      raise NotImplemented
