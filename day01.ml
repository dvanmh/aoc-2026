open Fun
open Scanf
open Str
open Utils

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
let parse_input input =
  split_lines input |> List.map int_of_string
  |> List.fold_left
       (flip (flip IntMap.update (compose Option.some (Option.fold ~none:1 ~some:succ))))
       IntMap.empty
  |> IntMap.to_list
  |> List.sort (fun a b -> compare (snd a) (snd b))

let solve_p1 input =
  parse_input input |> List.rev |> List.take 3 |> List.map fst |> List.fold_left ( * ) 1
  |> string_of_int

let solve_p2 input =
  parse_input input |> List.take 3 |> List.map fst |> List.fold_left ( * ) 1 |> string_of_int

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
