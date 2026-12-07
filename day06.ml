open Fun
open Scanf
open Str
open Utils

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
let parse_input input =
  split_lines input
  |> List.map (fun l ->
      sscanf l "%d-%s" (fun a b -> (a, String.split_on_char ',' b |> List.map int_of_string)))
  |> List.fold_left
       (fun acc (id, conns) ->
         List.fold_left
           (fun acc conn ->
             IntMap.update conn
               (function Some prev_conns -> Some (id :: prev_conns) | None -> Some [ id ])
               acc)
           acc conns
         |> IntMap.update id (function
           | Some prev_conns -> Some (conns @ prev_conns)
           | None -> Some conns))
       IntMap.empty

let bfs pred id grid =
  let visited = ref (IntSet.singleton id) in
  let queue = Queue.create () in
  Queue.add (id, 0) queue;

  let rec loop () =
    match Queue.take_opt queue with
    | None -> None
    | Some (curr, dist) ->
        let nexts = IntMap.find curr grid in
        if pred curr nexts dist then Some (curr, dist)
        else (
          nexts
          |> List.iter (fun next ->
              if not (IntSet.mem next !visited) then (
                visited := IntSet.add next !visited;
                Queue.add (next, dist + 1) queue));
          loop ())
  in
  loop ()

let lights_at ~dist ~from grid =
  let visited = ref (IntSet.singleton from) in
  let queue = Queue.create () in
  Queue.add (from, 0) queue;

  let lights = ref IntSet.empty in

  let rec loop () =
    match Queue.take_opt queue with
    | None -> ()
    | Some (curr, d) ->
        if d > dist then ()
        else (
          if d = dist then lights := IntSet.add curr !lights;
          IntMap.find curr grid
          |> List.iter (fun next ->
              if not (IntSet.mem next !visited) then (
                visited := IntSet.add next !visited;
                Queue.add (next, d + 1) queue));
          loop ())
  in
  loop ();

  !lights

let solve_p1 input =
  let grid = parse_input input in

  let corner1, _ =
    grid |> IntMap.to_seq |> Seq.find (fun (_, conns) -> List.length conns = 2) |> Option.get
  in
  let corner2, grid_length =
    bfs (fun curr nexts _ -> curr != corner1 && List.length nexts = 2) corner1 grid |> Option.get
  in

  let light_line_over_middle = lights_at ~dist:grid_length ~from:corner1 grid in
  let middle, _ =
    bfs
      (fun curr _ dist -> dist = grid_length && IntSet.mem curr light_line_over_middle)
      corner2 grid
    |> Option.get
  in

  middle |> string_of_int

let solve_p2 input =
  let grid = parse_input input in

  let x1, y1 = (47, 30) in
  let _x2, _y2 = (29, 59) in
  let _x3, _y3 = (56, 35) in

  let corner1, _ =
    grid |> IntMap.to_seq |> Seq.find (fun (_, conns) -> List.length conns = 2) |> Option.get
  in
  let corner2, _ =
    bfs (fun curr nexts _ -> curr != corner1 && List.length nexts = 2) corner1 grid |> Option.get
  in
  let corner3, grid_length =
    bfs
      (fun curr nexts _ -> curr != corner1 && curr != corner2 && List.length nexts = 2)
      corner1 grid
    |> Option.get
  in

  let _, c1_d2026 = bfs (fun curr _ _ -> curr = 2026) corner1 grid |> Option.get in
  let _, c2_d2026 = bfs (fun curr _ _ -> curr = 2026) corner2 grid |> Option.get in
  let _, c3_d2026 = bfs (fun curr _ _ -> curr = 2026) corner3 grid |> Option.get in
  let c12_d2026 = (c1_d2026 + c2_d2026 - grid_length) / 2 in
  let c13_d2026 = (c1_d2026 + c3_d2026 - grid_length) / 2 in

  let _, c1_d1 = bfs (fun curr _ _ -> curr = 1) corner1 grid |> Option.get in
  let _, c2_d1 = bfs (fun curr _ _ -> curr = 1) corner2 grid |> Option.get in
  let _, c3_d1 = bfs (fun curr _ _ -> curr = 1) corner3 grid |> Option.get in
  let c12_d1 = (c1_d1 + c2_d1 - grid_length) / 2 in
  let c13_d1 = (c1_d1 + c3_d1 - grid_length) / 2 in

  let _, c1_d2 = bfs (fun curr _ _ -> curr = 2) corner1 grid |> Option.get in
  let _, c2_d2 = bfs (fun curr _ _ -> curr = 2) corner2 grid |> Option.get in
  let _, c3_d2 = bfs (fun curr _ _ -> curr = 2) corner3 grid |> Option.get in
  let c12_d2 = (c1_d2 + c2_d2 - grid_length) / 2 in
  let c13_d2 = (c1_d2 + c3_d2 - grid_length) / 2 in

  let _, c1_d3 = bfs (fun curr _ _ -> curr = 3) corner1 grid |> Option.get in
  let _, c2_d3 = bfs (fun curr _ _ -> curr = 3) corner2 grid |> Option.get in
  let c12_d3 = (c1_d3 + c2_d3 - grid_length) / 2 in

  let x2026, y2026 =
    if c12_d1 > c12_d2 then
      if c13_d1 > c13_d2 then
        if c12_d1 > c12_d3 then
          (* y          *)
          (* ^  c1--c2  *)
          (* |  |       *)
          (* |  c3      *)
          (* |          *)
          (* O------> x *)
          let cx1, cy1 = (x1 - c13_d1, y1 + c12_d1) in
          (cx1 + c13_d2026, cy1 - c12_d2026)
        else
          (* y          *)
          (* ^  c1--c3  *)
          (* |  |       *)
          (* |  c2      *)
          (* |          *)
          (* O------> x *)
          let cx1, cy1 = (x1 - c12_d1, y1 + c13_d1) in
          (cx1 + c12_d2026, cy1 - c13_d2026)
      else if c12_d1 > c12_d3 then
        (* y          *)
        (* ^  c2--c1  *)
        (* |       |  *)
        (* |      c3  *)
        (* |          *)
        (* O------> x *)
        let cx1, cy1 = (x1 + c13_d1, y1 + c12_d1) in
        (cx1 - c13_d2026, cy1 - c12_d2026)
      else
        (* y          *)
        (* ^  c2      *)
        (* |  |       *)
        (* |  c1--c3  *)
        (* |          *)
        (* O------> x *)
        let cx1, cy1 = (x1 - c12_d1, y1 - c13_d1) in
        (cx1 + c12_d2026, cy1 + c13_d2026)
    else if c13_d1 > c13_d2 then
      if c12_d1 > c12_d3 then
        (* y          *)
        (* ^  c3--c1  *)
        (* |       |  *)
        (* |      c2  *)
        (* |          *)
        (* O------> x *)
        let cx1, cy1 = (x1 + c12_d1, y1 + c13_d1) in
        (cx1 - c12_d2026, cy1 - c13_d2026)
      else
        (* y          *)
        (* ^  c3      *)
        (* |  |       *)
        (* |  c1--c2  *)
        (* |          *)
        (* O------> x *)
        let cx1, cy1 = (x1 - c13_d1, y1 - c12_d1) in
        (cx1 + c13_d2026, cy1 + c12_d2026)
    else if c12_d1 > c12_d3 then
      (* y          *)
      (* ^      c2  *)
      (* |       |  *)
      (* |  c3--c1  *)
      (* |          *)
      (* O------> x *)
      let cx1, cy1 = (x1 + c12_d1, y1 - c13_d1) in
      (cx1 - c12_d2026, cy1 + c13_d2026)
    else
      (* y          *)
      (* ^      c3  *)
      (* |       |  *)
      (* |  c2--c1  *)
      (* |          *)
      (* O------> x *)
      let cx1, cy1 = (x1 + c13_d1, y1 - c12_d1) in
      (cx1 - c13_d2026, cy1 + c12_d2026)
  in

  string_of_int x2026 ^ "," ^ string_of_int y2026

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
