open Fun
open Scanf
open Str
open Utils

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
let parse_input input = split_lines input |> List.map String.to_seq

let count_instructions barcode =
  Seq.ints 1
  |> Seq.drop_while (fun count ->
      chunks_of count barcode
      |> fold_opt_seq
           (fun acc chunk ->
             zip_longest ~default1:'?' ~default2:'?' acc chunk
             |> List.map (fun (a, b) ->
                 match (a, b) with
                 | '?', b -> Some b
                 | a, '?' -> Some a
                 | a, b when a = b -> Some a
                 | _, _ -> None)
             |> fold_opt_list
                  (fun acc c -> match c with Some c -> Some (c :: acc) | None -> None)
                  []
             |> Option.map List.rev)
           (List.init count (const '?'))
      |> Option.is_none)
  |> Seq.uncons |> Option.get |> fst

let solve_p1 input =
  parse_input input |> List.map count_instructions |> List.fold_left ( + ) 0 |> string_of_int

let solve_p2 input =
  parse_input input |> List.to_seq |> Seq.concat |> count_instructions |> string_of_int

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
