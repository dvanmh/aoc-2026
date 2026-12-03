open Fun
open Scanf
open Str
open Utils

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
let parse_input input =
  split_lines input |> Array.of_list |> Array.map (fun l -> l |> String.to_seq |> Array.of_seq)

let has_tree x y map =
  if y >= 0 && y < Array.length map && x >= 0 && x < Array.length map.(y) then map.(y).(x) = '#'
  else false

let count_squares cx cy map =
  Seq.ints 1
  |> Seq.take (min (Array.length map - cy) (Array.length map.(0) - cx) - 1)
  |> Seq.map (fun size ->
      has_tree cx (cy + size) map
      && has_tree (cx + size) cy map
      && has_tree (cx + size) (cy + size) map)
  |> Seq.map Bool.to_int |> Seq.fold_left ( + ) 0

let solve_p1 input =
  let map = parse_input input in
  map
  |> mapi_matrix_seq (fun x y cell -> if cell = '#' then count_squares x y map else 0)
  |> Seq.fold_left ( + ) 0 |> string_of_int

let count_squares_rotated cx cy map =
  pairs (1, Array.length map.(0) - cx) (0, Array.length map - cy)
  |> Seq.map (fun (dx, dy) ->
      has_tree (cx + dx) (cy + dy) map
      && has_tree (cx - dy) (cy + dx) map
      && has_tree (cx + dx - dy) (cy + dy + dx) map)
  |> Seq.map Bool.to_int |> Seq.fold_left ( + ) 0

let solve_p2 input =
  let map = parse_input input in
  map
  |> mapi_matrix_seq (fun x y cell -> if cell = '#' then count_squares_rotated x y map else 0)
  |> Seq.fold_left ( + ) 0 |> string_of_int

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
