open Fun
open Scanf
open Str
open Utils

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
type button =
  | Append of int
  | Multiply of int
  | Divide of int
  | Replace of char * char
  | Oct
  | Bksp

let parse_input input =
  String.split_on_char ' ' input
  |> List.map (fun b -> String.sub b 1 (String.length b - 2))
  |> List.map (fun btn ->
      match btn.[0] with
      | '0' .. '9' -> (
          match sscanf_opt btn "%c->%c" (fun a b -> (a, b)) with
          | Some (a, b) -> Replace (a, b)
          | None -> Append (int_of_string btn))
      | '*' -> Multiply (String.sub btn 1 (String.length btn - 1) |> int_of_string)
      | '/' -> Divide (String.sub btn 1 (String.length btn - 1) |> int_of_string)
      | 'o' -> Oct
      | 'b' -> Bksp
      | _ -> assert false)

let press_button value btn =
  match btn with
  | Append n -> (value * 10) + n
  | Multiply n -> value * n
  | Divide n -> value / n
  | Replace (a, b) ->
      string_of_int value |> String.map (fun c -> if c == a then b else c) |> int_of_string
  | Oct -> Printf.sprintf "%o" value |> int_of_string
  | Bksp -> value / 10

let rec permutations_up_to n btns =
  match n with
  | 0 -> Seq.empty
  | 1 -> btns |> List.to_seq |> Seq.map List.singleton
  | n ->
      let lower_perms = permutations_up_to (n - 1) btns in
      Seq.append lower_perms
        (lower_perms
        |> Seq.concat_map (fun perm -> btns |> List.to_seq |> Seq.map (fun btn -> btn :: perm)))

let solve_p1 input =
  parse_input input |> permutations_up_to 3
  |> Seq.map (List.fold_left press_button 0)
  |> IntSet.of_seq
  |> flip (IntSet.fold ( + )) 0
  |> string_of_int

let solve_p2 input =
  let btns = parse_input input in
  let visited = ref IntSet.empty in

  let rec traverse v =
    if not (IntSet.mem v !visited) then (
      visited := IntSet.add v !visited;
      btns |> List.map (press_button v) |> List.filter (( >= ) 9999) |> List.iter traverse)
  in
  traverse 0;

  !visited |> (flip (IntSet.fold ( + ))) 0 |> string_of_int

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
