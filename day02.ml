open Fun
open Scanf
open Str
open Utils

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
let parse_input input =
  String.to_seq input
  |> Seq.map (fun c ->
      match c with
      | 'o' -> 1
      | 'y' -> 2
      | 'g' -> 3
      | 'b' -> 4
      | 'v' -> 5
      | 'r' -> 6
      | _ -> assert false)

let solve_p1 input =
  let cycle, offset =
    parse_input input
    |> Seq.fold_left (fun (cycle, offset) w -> (cycle + (w <= offset |> Bool.to_int), w)) (0, 0)
  in
  (cycle * 6) + offset |> string_of_int

let solve_p2 input =
  let prog = parse_input input |> List.of_seq in
  let switch_count, switch_dist, _ =
    prog |> IntSet.of_list |> IntSet.to_rev_seq
    |> Seq.fold_left
         (fun (switch_count, switch_dist, last_w) w ->
           (switch_count + 1, switch_dist + (6 - (last_w - w)), w))
         (0, 0, 6)
  in
  ((List.length prog - switch_count) * 6) + switch_dist |> string_of_int

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
