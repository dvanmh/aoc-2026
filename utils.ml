module StringSet = Set.Make (String)
module CharSet = Set.Make (Char)
module IntSet = Set.Make (Int)
module FloatSet = Set.Make (Float)
module StringMap = Map.Make (String)
module CharMap = Map.Make (Char)
module IntMap = Map.Make (Int)
module FloatMap = Map.Make (Float)

let split_lines s = String.split_on_char '\n' s
let split_blocks s = Str.split_delim (Str.regexp_string "\n\n") s

let rec dump_obj (o : Obj.t) : string =
  if Obj.is_int o then string_of_int (Obj.magic o : int)
  else
    let tag = Obj.tag o in
    if tag = Obj.string_tag then Printf.sprintf "%S" (Obj.magic o : string)
    else if tag = Obj.double_tag then string_of_float (Obj.magic o : float)
    else if tag = Obj.closure_tag || tag = Obj.infix_tag then "<fun>"
    else if tag < Obj.no_scan_tag then
      let fields = List.init (Obj.size o) (fun i -> dump_obj (Obj.field o i)) in
      Printf.sprintf "Tag%d(%s)" tag (String.concat ", " fields)
    else Printf.sprintf "<abstract:%d>" tag

let debug (x : 'a) : unit = print_endline (dump_obj (Obj.repr x))
let fold_left1 f = function [] -> None | h :: t -> Some (List.fold_left f h t)

module Bitset = struct
  type t = Bytes.t

  let create n =
    let num_bytes = (n + 7) / 8 in
    Bytes.make num_bytes '\000'

  let set t i =
    let byte_idx = i lsr 3 in
    let bit_mask = 1 lsl (i land 7) in
    let cur = Char.code (Bytes.get t byte_idx) in
    Bytes.set t byte_idx (Char.chr (cur lor bit_mask))

  let clear t i =
    let byte_idx = i lsr 3 in
    let bit_mask = lnot (1 lsl (i land 7)) in
    let cur = Char.code (Bytes.get t byte_idx) in
    Bytes.set t byte_idx (Char.chr (cur land bit_mask))

  let mem t i =
    let byte_idx = i lsr 3 in
    let bit_mask = 1 lsl (i land 7) in
    Char.code (Bytes.get t byte_idx) land bit_mask <> 0
end

module Vec2 = struct
  type t = { x : int; y : int }

  let compare = Stdlib.compare
  let equal a b = compare a b = 0
  let zero = { x = 0; y = 0 }
  let add a b = { x = a.x + b.x; y = a.y + b.y }
  let sub a b = { x = a.x - b.x; y = a.y - b.y }
  let scale s v = { x = s * v.x; y = s * v.y }
  let neg v = { x = -v.x; y = -v.y }
end

module Vec2Set = Set.Make (Vec2)
module Vec2Map = Map.Make (Vec2)

let all_dirs = Vec2.[ { x = 1; y = 0 }; { x = -1; y = 0 }; { x = 0; y = 1 }; { x = 0; y = -1 } ]

let in_bound grid (pos : Vec2.t) =
  pos.y >= 0 && pos.x >= 0 && pos.y < Array.length grid && pos.x < Array.length grid.(pos.y)

let split_at n lst =
  let rec aux i acc = function
    | [] -> (List.rev acc, [])
    | h :: t as l -> if i <= 0 then (List.rev acc, l) else aux (i - 1) (h :: acc) t
  in
  aux n [] lst

let range a b = if a > b then Seq.empty else Seq.ints a |> Seq.take (b - a)

let pairs (lo1, hi1) (lo2, hi2) =
  range lo1 hi1 |> Seq.concat_map (fun i -> range lo2 hi2 |> Seq.map (fun j -> (i, j)))

let mapi_matrix_seq f matrix =
  Array.to_seqi matrix
  |> Seq.concat_map (fun (r, row) -> Array.to_seqi row |> Seq.map (fun (c, cell) -> f c r cell))

let chunks_of n seq =
  let rec take n seq acc =
    if n = 0 then (List.rev acc, seq)
    else
      match seq () with
      | Seq.Nil -> (List.rev acc, Seq.empty)
      | Seq.Cons (x, tl) -> take (n - 1) tl (x :: acc)
  in
  Seq.unfold
    (fun seq -> match take n seq [] with [], _ -> None | chunk, rest -> Some (chunk, rest))
    seq

let zip_longest ~default1 ~default2 l1 l2 =
  let rec aux acc = function
    | [], [] -> List.rev acc
    | x :: xs, [] -> aux ((x, default2) :: acc) (xs, [])
    | [], y :: ys -> aux ((default1, y) :: acc) ([], ys)
    | x :: xs, y :: ys -> aux ((x, y) :: acc) (xs, ys)
  in
  aux [] (l1, l2)

let rec fold_opt_seq f acc seq =
  match seq () with
  | Seq.Nil -> Some acc
  | Seq.Cons (x, rest) -> (
      match f acc x with None -> None | Some acc' -> fold_opt_seq f acc' rest)

let rec fold_opt_list f acc = function
  | [] -> Some acc
  | x :: rest -> ( match f acc x with None -> None | Some acc' -> fold_opt_list f acc' rest)
