open Fun
open Scanf
open Str
open Utils
module C = Complex

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
let parse_input input =
  sscanf input "Seed: %s\nPassword start: %d\nPassword length: %d" (fun seed start len ->
      (seed, start, len))

let required_step i =
  (* Solve n in (n * (n + 1)) / 2 = i + 1 *)
  let sqrt_delta = Float.sqrt (0.25 +. (2.0 *. float_of_int (i + 1))) in
  let n = if sqrt_delta >= 0.5 then -0.5 +. sqrt_delta else -0.5 -. sqrt_delta in
  Float.ceil n |> int_of_float

let rec get_char seed i =
  let i = i - String.length seed in

  let step = required_step i in
  let start_i = step * (step - 1) / 2 in
  let copy_start_i = (step * 2) - 2 in
  let copy_i = copy_start_i - (i - start_i) in

  if copy_i >= String.length seed then get_char seed copy_i else seed.[copy_i]

let generate_password seed pass_start pass_len =
  Seq.ints (pass_start - 1) |> Seq.take pass_len |> Seq.map (get_char seed) |> String.of_seq

let solve_p1 input =
  let seed, pass_start, pass_len = parse_input input in
  generate_password seed pass_start pass_len

let solve_p2 input =
  let seed, pass_start, pass_len = parse_input input in
  let pass_start = pass_start + 100000000000000 in
  generate_password seed pass_start pass_len

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
