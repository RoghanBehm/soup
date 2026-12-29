open Token
open Lexer
open Parser
open Eval
open Resolver
open Typecheck
open Elaboration
open Anf

let run src =
  src |> String.to_seq |> List.of_seq |> lex |> parse |> resolve StringMap.empty
  |> string_of_expr

let types src =
  src |> String.to_seq |> List.of_seq |> lex |> parse |> resolve StringMap.empty
  |> type_of

let uncurry f (a, b) = f a b

let elaborated src =
  src |> String.to_seq |> List.of_seq |> lex |> parse |> resolve StringMap.empty
  |> infer Sub.empty Env.empty |> uncurry elaborate |> snd

let typed_ast src = elaborated src |> show_typed_expr

let anf src = elaborated src |> normalise |> string_of_anf
