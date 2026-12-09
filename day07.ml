open Fun
open Scanf
open Str
open Utils
module C = Complex

(* Meta *)
let part = 2
let will_submit = false

(* Solutions *)
type term = { var : string; coeff : float }
type equation = { expr : term list; const : C.t }

let parse_input input =
  split_lines input
  |> List.map (fun l ->
      [
        (fun () ->
          sscanf_opt l "%s is at %f,%f" (fun loc x y ->
              { expr = [ { var = loc; coeff = 1.0 } ]; const = { C.re = x; im = y } }));
        (fun () ->
          sscanf_opt l "%s is %f,%f from %s" (fun loc dx dy target ->
              {
                expr = [ { var = loc; coeff = 1.0 }; { var = target; coeff = -1.0 } ];
                const = { C.re = dx; im = dy };
              }));
        (fun () ->
          sscanf_opt l "%s is between %s and %s" (fun loc a b ->
              {
                expr =
                  [
                    { var = loc; coeff = 2.0 }; { var = a; coeff = -1.0 }; { var = b; coeff = -1.0 };
                  ];
                const = { C.re = 0.0; im = 0.0 };
              }));
      ]
      |> List.find_map (fun parse -> parse ())
      |> Option.get)

let merge_terms eq =
  let new_expr =
    eq.expr |> List.to_seq
    |> Seq.fold_lefti
         (fun acc i { var; coeff } ->
           if List.exists (fun { var = acc_var; _ } -> acc_var = var) acc then acc
           else
             (eq.expr |> List.to_seq
             |> Seq.fold_lefti
                  (fun jacc j { var = jvar; coeff = jcoeff } ->
                    if jvar = jacc.var && i <> j then { var = jvar; coeff = jcoeff +. jacc.coeff }
                    else jacc)
                  { var; coeff })
             :: acc)
         []
    |> List.filter (fun { coeff; _ } -> coeff <> 0.0)
  in
  { expr = new_expr; const = eq.const }

let substitute_term term pivots =
  StringMap.find_opt term.var pivots
  |> Option.map (fun pivot ->
      ( pivot.expr
        |> List.filter (fun { var; _ } -> var <> term.var)
        |> List.map (fun { var; coeff } -> { var; coeff = -.(term.coeff *. coeff) }),
        C.mul { C.re = -.term.coeff; im = 0.0 } pivot.const ))

let substitute_eq eq pivots =
  let new_eq, substituted =
    eq.expr
    |> List.fold_left
         (fun ({ expr; const }, substituted) term ->
           match substitute_term term pivots with
           | Some (new_terms, add_const) ->
               ({ expr = new_terms @ expr; const = C.add const add_const }, true)
           | None -> ({ expr = term :: expr; const }, substituted))
         ({ expr = []; const = eq.const }, false)
  in
  (new_eq |> merge_terms, substituted)

let make_new_pivot eq =
  let new_pivot =
    eq.expr
    |> List.fold_left
         (fun pivot term -> if Float.abs term.coeff > Float.abs pivot.coeff then term else pivot)
         (List.hd eq.expr)
  in
  let new_pivot_eq =
    {
      expr = eq.expr |> List.map (fun { var; coeff } -> { var; coeff = coeff /. new_pivot.coeff });
      const = C.div eq.const { C.re = new_pivot.coeff; im = 0.0 };
    }
  in
  (new_pivot.var, new_pivot_eq)

let build_pivots eqs =
  let pivots = ref StringMap.empty in
  eqs
  |> List.iter (fun eq ->
      let rec substitute_loop eq =
        let new_eq, substituted = substitute_eq eq !pivots in
        if substituted then substitute_loop new_eq else new_eq
      in
      let new_eq = substitute_loop eq in

      if List.length new_eq.expr = 0 then assert (new_eq.const = C.zero)
      else
        let new_pivot, new_pivot_eq = make_new_pivot new_eq in
        pivots := StringMap.add new_pivot new_pivot_eq !pivots);

  !pivots

let rec value_of var pivots =
  match StringMap.find_opt var pivots with
  | None -> { expr = [ { var; coeff = 1.0 } ]; const = C.zero }
  | Some pivot ->
      pivot.expr
      |> List.fold_left
           (fun { expr = ae; const = ac } { var = v; coeff = c } ->
             if v = var then { expr = ae; const = ac }
             else
               let { expr; const } = value_of v pivots in
               {
                 expr = (expr |> List.map (fun t -> { var = t.var; coeff = -.(t.coeff *. c) })) @ ae;
                 const = const |> C.mul { C.re = c; im = 0.0 } |> C.sub ac;
               }
               |> merge_terms)
           { expr = []; const = pivot.const }

let coordinates_of loc pivots =
  let { expr; const } = value_of loc pivots in
  assert (List.is_empty expr);
  const

let solve_p1 input =
  let coords = parse_input input |> build_pivots |> coordinates_of "SHOVEL" in
  (int_of_float coords.re |> string_of_int) ^ "," ^ (int_of_float coords.im |> string_of_int)

let solve_p2 input =
  let coords = parse_input input |> build_pivots |> coordinates_of "X" in
  (int_of_float coords.re |> string_of_int) ^ "," ^ (int_of_float coords.im |> string_of_int)

(* Processing *)
let () = Aoc.process solve_p1 solve_p2 part will_submit
