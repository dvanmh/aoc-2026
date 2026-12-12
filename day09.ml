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
  split_lines input
  |> List.map (fun l ->
      l |> String.to_seq
      |> Seq.map (function
        | ('#' | '|' | '-' | 'F' | '7' | 'L' | 'J') as c -> [ c ]
        | '.' -> [ '|'; '-'; 'F'; '7'; 'L'; 'J' ]
        | _ -> assert false)
      |> Array.of_seq)
  |> Array.of_list

let tile_connect_directions =
  Vec2.(
    function
    | '|' -> [ { x = 0; y = 1 }; { x = 0; y = -1 } ]
    | '-' -> [ { x = 1; y = 0 }; { x = -1; y = 0 } ]
    | 'F' -> [ { x = 1; y = 0 }; { x = 0; y = 1 } ]
    | '7' -> [ { x = -1; y = 0 }; { x = 0; y = 1 } ]
    | 'L' -> [ { x = 1; y = 0 }; { x = 0; y = -1 } ]
    | 'J' -> [ { x = -1; y = 0 }; { x = 0; y = -1 } ]
    | _ -> assert false)

type connectivity = Connectable | Unconnectable | Unknown

let check_pos_connectivity board pos dir =
  if not (in_bound board pos) then Unconnectable
  else
    match board.(pos.y).(pos.x) with
    | [ '#' ] -> Unconnectable
    | tile_states ->
        let tile_states_connectable =
          tile_states |> List.map (compose (List.mem (Vec2.neg dir)) tile_connect_directions)
        in
        if tile_states_connectable |> List.for_all id then Connectable
        else if tile_states_connectable |> List.for_all not then Unconnectable
        else Unknown

let is_tile_invalid board tile pos =
  match tile with
  | '#' -> false
  | tile ->
      let tile_dirs = tile_connect_directions tile in
      let not_tile_dirs = all_dirs |> List.filter (fun dir -> tile_dirs |> List.mem dir |> not) in
      tile_dirs
      |> List.map (fun dir -> check_pos_connectivity board (Vec2.add pos dir) dir)
      |> List.mem Unconnectable
      || not_tile_dirs
         |> List.map (fun dir -> check_pos_connectivity board (Vec2.add pos dir) dir)
         |> List.mem Connectable

let deduce_board board =
  (* Deducing back and forth collapses states faster *)
  let reversed = ref false in
  let new_tile_states_deduced = ref true in
  while !new_tile_states_deduced do
    new_tile_states_deduced := false;

    Seq.ints 0
    |> Seq.take (Array.length board)
    |> Seq.iter (fun y ->
        let y = if !reversed then Array.length board - y - 1 else y in
        let r = board.(y) in
        Seq.ints 0
        |> Seq.take (Array.length r)
        |> Seq.iter (fun x ->
            let x = if !reversed then Array.length r - x - 1 else x in
            let tile_states = r.(x) in
            if List.length tile_states > 1 then
              r.(x) <-
                tile_states
                |> List.concat_map (fun tile ->
                    if is_tile_invalid board tile Vec2.{ x; y } then (
                      new_tile_states_deduced := true;
                      [])
                    else [ tile ])));

    reversed := not !reversed
  done

let printing_time board =
  board |> Array.to_seq
  |> Seq.fold_lefti
       (fun acc y r ->
         r |> Array.to_seq
         |> Seq.fold_lefti
              (fun acc x tile_states ->
                (match tile_states with
                  | [ '|' ] -> 2
                  | [ '-' ] -> 3
                  | [ 'F' ] -> 5
                  | [ '7' ] -> 7
                  | [ 'L' ] -> 11
                  | [ 'J' ] -> 13
                  | _ -> 0)
                * (1 + y + (x * 1000))
                + acc)
              acc)
       0

let solve_p1 input =
  let board = parse_input input in

  deduce_board board;

  printing_time board |> string_of_int

let collect_set pos board disjoint_set =
  let rec loop (p : Vec2.t) =
    if not (in_bound board p) then ()
    else if Vec2Map.mem p !disjoint_set then ()
    else
      match board.(p.y).(p.x) with
      | [ tile ] when tile <> '#' ->
          disjoint_set := Vec2Map.add p pos !disjoint_set;
          tile_connect_directions tile |> List.map (Vec2.add p) |> List.iter loop
      | _ -> ()
  in
  loop pos

let build_disjoint_set board =
  let disjoint_set = ref Vec2Map.empty in
  board
  |> Array.iteri (fun y r -> r |> Array.iteri (fun x _ -> collect_set { x; y } board disjoint_set));
  !disjoint_set

let rec find_root pos disjoint_set =
  match Vec2Map.find_opt pos !disjoint_set with
  | None -> None
  | Some next_pos when next_pos = pos -> Some pos
  | Some next_pos -> (
      match find_root next_pos disjoint_set with
      | Some res ->
          disjoint_set := Vec2Map.add pos res !disjoint_set;
          Some res
      | None -> None)

let union a b disjoint_set =
  match (find_root a disjoint_set, find_root b disjoint_set) with
  | None, _ | _, None -> None
  | Some root_a, Some root_b when root_a = root_b -> Some root_b
  | Some root_a, Some root_b ->
      disjoint_set := Vec2Map.add root_a root_b !disjoint_set;
      Some root_b

let tile_makes_loop board tile pos disjoint_set =
  let known_poses, unknown_poses =
    tile_connect_directions tile
    |> List.map (Vec2.add pos)
    |> List.partition (fun (p : Vec2.t) ->
        match board.(p.y).(p.x) with [ tile ] when tile <> '#' -> true | _ -> false)
  in

  if List.length known_poses <> 1 || List.length unknown_poses <> 1 then false
  else
    let known_pos = List.hd known_poses in
    let unknown_pos = List.hd unknown_poses in

    let adj_unknown_poses =
      board.(unknown_pos.y).(unknown_pos.x)
      |> List.filter_map (fun unknown_tile ->
          let adj_unknown_poses =
            tile_connect_directions unknown_tile
            |> List.filter (( <> ) (Vec2.sub pos unknown_pos))
            |> List.map (Vec2.add unknown_pos)
          in
          if List.length adj_unknown_poses = 1 then Some (List.hd adj_unknown_poses) else None)
    in

    adj_unknown_poses
    |> List.for_all (fun adj_unknown_pos ->
        find_root known_pos disjoint_set = find_root adj_unknown_pos disjoint_set)

let count_traces board =
  board
  |> Array.fold_left
       (fun acc r ->
         r
         |> Array.fold_left
              (fun ((traces, known_traces) as acc) tile_states ->
                match tile_states with
                | [ '#' ] -> acc
                | [ tile ] -> (traces + 1, known_traces + 1)
                | _ -> (traces + 1, known_traces))
              acc)
       (0, 0)

let complete_board board =
  let disjoint_set = ref (build_disjoint_set board) in
  let trace_count, known_trace_count = count_traces board in
  let known_trace_count = ref known_trace_count in

  let reversed = ref false in
  let new_tile_states_deduced = ref true in
  while !new_tile_states_deduced do
    new_tile_states_deduced := false;

    Seq.ints 0
    |> Seq.take (Array.length board)
    |> Seq.iter (fun y ->
        let y = if !reversed then Array.length board - y - 1 else y in
        let r = board.(y) in
        Seq.ints 0
        |> Seq.take (Array.length r)
        |> Seq.iter (fun x ->
            let x = if !reversed then Array.length r - x - 1 else x in
            let tile_states = r.(x) in
            if List.length tile_states > 1 then (
              r.(x) <-
                tile_states
                |> List.concat_map (fun tile ->
                    if is_tile_invalid board tile Vec2.{ x; y } then (
                      new_tile_states_deduced := true;
                      [])
                    else if
                      (* Only deduced if the loop is shorter than the one we need *)
                      trace_count - !known_trace_count > 2
                      && tile_makes_loop board tile Vec2.{ x; y } disjoint_set
                    then (
                      new_tile_states_deduced := true;
                      [])
                    else [ tile ]);
              match r.(x) with
              | [ tile ] ->
                  known_trace_count := !known_trace_count + 1;

                  disjoint_set := Vec2Map.add { x; y } Vec2.{ x; y } !disjoint_set;
                  tile_connect_directions tile
                  |> List.map (Vec2.add { x; y })
                  |> List.fold_left
                       (fun root adj_root ->
                         match union root adj_root disjoint_set with
                         | Some new_root -> new_root
                         | None -> root)
                       Vec2.{ x; y }
                  |> ignore
              | _ -> ())));

    reversed := not !reversed
  done;

  ()

let solve_p2 input =
  let board = parse_input input in

  deduce_board board;
  complete_board board;

  printing_time board |> string_of_int

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
