open Fun
open Scanf
open Str
open Utils
module C = Complex

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
type action = Add | Sub
type condition = GreaterThan | LessThan

type instruction = {
  action : action;
  value : int;
  cond : (condition * int) option;
  apply : int -> int;
}

let parse_input input =
  split_lines input
  |> List.map (fun l ->
      [
        (fun () ->
          sscanf_opt l "acc = acc + %d if acc > %d" (fun x y ->
              {
                action = Add;
                value = x;
                cond = Some (GreaterThan, y);
                apply = (fun acc -> if acc > y then acc + x else acc);
              }));
        (fun () ->
          sscanf_opt l "acc = acc + %d if acc < %d" (fun x y ->
              {
                action = Add;
                value = x;
                cond = Some (LessThan, y);
                apply = (fun acc -> if acc < y then acc + x else acc);
              }));
        (fun () ->
          sscanf_opt l "acc = acc + %d" (fun x ->
              { action = Add; value = x; cond = None; apply = (fun acc -> acc + x) }));
        (fun () ->
          sscanf_opt l "acc = %d - acc if acc > %d" (fun x y ->
              {
                action = Sub;
                value = x;
                cond = Some (GreaterThan, y);
                apply = (fun acc -> if acc > y then x - acc else acc);
              }));
        (fun () ->
          sscanf_opt l "acc = %d - acc if acc < %d" (fun x y ->
              {
                action = Sub;
                value = x;
                cond = Some (LessThan, y);
                apply = (fun acc -> if acc < y then x - acc else acc);
              }));
        (fun () ->
          sscanf_opt l "acc = %d - acc" (fun x ->
              { action = Sub; value = x; cond = None; apply = (fun acc -> x - acc) }));
      ]
      |> List.find_map (fun parse -> parse ())
      |> Option.get)

let solve_p1 input =
  parse_input input |> List.fold_left (fun acc inst -> inst.apply acc) 2026 |> string_of_int

let is_inf x = x = max_int || x = min_int

let sat_add a b =
  if is_inf a then a
  else if is_inf b then b
  else
    let s = a + b in
    if a >= 0 && b >= 0 && s < 0 then max_int else if a < 0 && b < 0 && s >= 0 then min_int else s

let sat_sub a b =
  if is_inf a then a
  else if b = max_int then min_int
  else if b = min_int then max_int
  else
    let d = a - b in
    if a >= 0 && b < 0 && d < 0 then max_int else if a < 0 && b >= 0 && d >= 0 then min_int else d

let apply_inst { action; value; _ } n =
  match action with Add -> sat_add n value | Sub -> sat_sub value n

let apply_inst_to_range inst (s, e, c) =
  let new_s, new_e = (apply_inst inst s, apply_inst inst e) in
  let new_s, new_e = if new_s > new_e then (new_e, new_s) else (new_s, new_e) in
  (new_s, new_e, c)

let satisfy_cond (cond_type, cond_value) n =
  match cond_type with GreaterThan -> n > cond_value | LessThan -> n < cond_value

let merge_ranges ranges =
  let merged, _, _ =
    ranges
    |> List.fold_left
         (fun acc (s, e, c) ->
           acc
           |> IntMap.update s (function None -> Some c | Some prev_c -> Some (prev_c + c))
           |> IntMap.update (sat_add e 1) (function
             | None -> Some (-c)
             | Some prev_c -> Some (prev_c - c)))
         IntMap.empty
    |> IntMap.to_list
    |> List.filter (fun (_, c) -> c <> 0)
    |> List.sort (fun (pa, _) (pb, _) -> compare pa pb)
    |> List.fold_left
         (fun (res, count, prev_pos) (pos, c) ->
           ( (match prev_pos with
             | Some prev_pos when count <> 0 -> (prev_pos, sat_sub pos 1, count) :: res
             | _ -> res),
             count + c,
             Some pos ))
         ([], 0, None)
  in
  merged |> List.rev

let count_locations target insts =
  insts
  |> List.fold_left
       (fun ranges ({ action; value; cond; _ } as inst) ->
         match cond with
         | None -> ranges |> List.map (apply_inst_to_range inst)
         | Some ((cond_type, cond_value) as cond) ->
             ranges
             |> List.concat_map (fun ((s, e, c) as range) ->
                 if satisfy_cond cond s && satisfy_cond cond e then
                   [ apply_inst_to_range inst range ]
                 else if (not (satisfy_cond cond s)) && not (satisfy_cond cond e) then [ range ]
                 else
                   match cond_type with
                   | GreaterThan ->
                       [ (s, cond_value, c); apply_inst_to_range inst (cond_value + 1, e, c) ]
                   | LessThan ->
                       [ apply_inst_to_range inst (s, cond_value - 1, c); (cond_value, e, c) ])
             |> merge_ranges)
       [ (min_int, max_int, 1) ]
  |> List.find_map (fun (s, e, c) -> if s <= target && target <= e then Some c else None)

let solve_p2 input = parse_input input |> count_locations 2026 |> Option.get |> string_of_int

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
