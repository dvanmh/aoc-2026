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
  split_blocks input
  |> List.map (fun b ->
      split_lines b |> List.map (fun l -> l |> String.to_seq |> Array.of_seq) |> Array.of_list)

let collect_robots_shelters region =
  region |> Array.to_seq
  |> Seq.fold_lefti
       (fun acc y r ->
         r |> Array.to_seq
         |> Seq.fold_lefti
              (fun (rs, ss) x -> function
                | '@' -> (Vec2.{ x; y } :: rs, ss) | 'S' -> (rs, Vec2.{ x; y } :: ss) | _ -> (rs, ss))
              acc)
       ([], [])

let valid_pos region pos = in_bound region pos && region.(pos.y).(pos.x) <> '#'

let build_dist_map region shelters =
  let queue = shelters |> List.map (fun ps -> (ps, 0)) |> List.to_seq |> Queue.of_seq in

  let rec loop dist_map =
    match Queue.take_opt queue with
    | None -> dist_map
    | Some (pos, _) when Vec2Map.mem pos dist_map -> loop dist_map
    | Some (pos, dist) ->
        let new_dist_map = Vec2Map.add pos dist dist_map in

        all_dirs
        |> List.map (Vec2.add pos)
        |> List.filter (fun next_pos ->
            valid_pos region next_pos && not (Vec2Map.mem next_pos new_dist_map))
        |> List.iter (fun next_pos -> Queue.add (next_pos, dist + 1) queue);

        loop new_dist_map
  in
  loop Vec2Map.empty

let solve_p1 input =
  parse_input input
  |> List.map (fun region ->
      let robots, shelters = collect_robots_shelters region in
      let dist_map = build_dist_map region shelters in
      robots |> List.map (flip Vec2Map.find dist_map) |> List.fold_left ( + ) 0)
  |> List.fold_left ( * ) 1 |> string_of_int

module StatePQ = Pqueue.MakeMin (struct
  type t = Vec2.t list * int * int

  let compare (_, s1, c1) (_, s2, c2) = Stdlib.compare (s1 + c1) (s2 + c2)
end)

module RobotsSet = Set.Make (struct
  type t = Vec2.t list

  let compare = Stdlib.compare
end)

let min_steps_left robots dist_map =
  robots |> List.map (flip Vec2Map.find dist_map) |> List.fold_left max min_int

let broadcast region robots dist_map =
  let queue = StatePQ.create () in
  StatePQ.add queue (robots, min_steps_left robots dist_map, 0);

  let rec loop visited =
    match StatePQ.pop_min queue with
    | None -> 0
    | Some (_, steps_left, count) when steps_left = 0 -> count
    | Some (prs, _, _) when RobotsSet.mem prs visited -> loop visited
    | Some (prs, _, count) ->
        let new_visited = RobotsSet.add prs visited in

        all_dirs
        |> List.map (fun next_dir ->
            prs
            |> List.map (fun pr ->
                let new_pr = Vec2.add pr next_dir in
                if valid_pos region new_pr then new_pr else pr))
        |> List.filter (fun next_prs -> not (RobotsSet.mem next_prs new_visited))
        |> List.iter (fun next_prs ->
            StatePQ.add queue (next_prs, min_steps_left next_prs dist_map, count + 1));

        loop new_visited
  in
  loop RobotsSet.empty

let solve_p2 input =
  parse_input input
  |> List.map (fun region ->
      let robots, shelters = collect_robots_shelters region in
      let dist_map = build_dist_map region shelters in
      broadcast region robots dist_map)
  |> List.fold_left ( * ) 1 |> string_of_int

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
