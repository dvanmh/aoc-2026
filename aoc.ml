let fmt_ns ns =
  let units = [ ("s", 1_000_000_000); ("ms", 1_000_000); ("µs", 1_000); ("ns", 1) ] in
  let rec go = function
    | [] -> "0ns"
    | (u, d) :: rest when ns >= d -> (
        let q = ns / d in
        match rest with
        | (u2, d2) :: _ ->
            let r = ns mod d / d2 in
            if r = 0 then Printf.sprintf "%d%s" q u else Printf.sprintf "%d%s%d%s" q u r u2
        | [] -> Printf.sprintf "%d%s" q u)
    | _ :: rest -> go rest
  in
  go units

let pp_span ppf span =
  Format.pp_print_string ppf (fmt_ns (Int64.to_int (Mtime.Span.to_uint64_ns span)))

let run_command ?stdin prog args =
  let argv = Array.of_list (prog :: args) in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let in_fd, in_w =
    match stdin with
    | None -> (Unix.stdin, None)
    | Some _ ->
        let r, w = Unix.pipe ~cloexec:true () in
        (r, Some w)
  in
  let pid = Unix.create_process prog argv in_fd out_w Unix.stderr in
  Unix.close out_w;
  (match (stdin, in_w) with
  | Some s, Some w ->
      Unix.close in_fd;
      let oc = Unix.out_channel_of_descr w in
      output_string oc s;
      close_out oc
  | _ -> ());
  let ic = Unix.in_channel_of_descr out_r in
  let output = In_channel.input_all ic in
  close_in ic;
  match Unix.waitpid [] pid with
  | _, Unix.WEXITED 0 -> output
  | _ -> failwith ("Command failed: " ^ prog)

let process_response html =
  run_command "xmllint" [ "--html"; "--xpath"; "normalize-space(//article/p)"; "-" ] ~stdin:html
  |> Str.global_replace (Str.regexp " \\[.*\\]") ""
  |> Str.substitute_first
       (Str.regexp_string "; you have to wait after submitting an answer before trying again")
       (fun _ -> "")
  |> Str.substitute_first
       (Str.regexp_string
          " If you're stuck, make sure you're using the full input data; there are also some \
           general tips on the about page, or you can ask for hints on the subreddit. Please wait \
           one minute before trying again.") (fun _ -> "")

let get_cookie = In_channel.with_open_text "cookie" In_channel.input_all |> String.trim

let download_input day =
  print_endline "Downloading input...";

  let cookie = get_cookie in
  let url = Printf.sprintf "https://adventofcode.com/2026/day/%d/input" day in
  let result =
    run_command "curl" [ "--silent"; "-b"; cookie; "-A"; "curl by manhdv2103@gmail.com"; url ]
  in

  (try Unix.mkdir "input" 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  Out_channel.with_open_text (Printf.sprintf "input/day%02d" day) (fun oc ->
      Out_channel.output_string oc result);

  result

let copy str = run_command "xsel" [ "--clipboard"; "--input" ] ~stdin:str |> ignore

let submit day part answer =
  print_endline "Submitting answer...";

  let cookie = get_cookie in
  let form_data = Printf.sprintf "level=%d&answer=%s" part answer in
  let url = Printf.sprintf "https://adventofcode.com/2026/day/%d/answer" day in
  let response =
    run_command "curl"
      [
        "--silent";
        "-b";
        cookie;
        "-A";
        "curl by manhdv2103@gmail.com";
        "-X";
        "POST";
        "-d";
        form_data;
        url;
      ]
  in

  process_response response |> print_endline

let get_input day =
  let input =
    try
      let input =
        In_channel.with_open_text (Printf.sprintf "input/day%02d" day) In_channel.input_all
      in

      match input with "" -> download_input day | i -> i
    with Sys_error e -> download_input day
  in

  if String.ends_with ~suffix:"\n" input then String.sub input 0 (String.length input - 1)
  else input

let get_day =
  let binary_name = Filename.basename Sys.executable_name in
  String.sub binary_name 3 2 |> int_of_string

let process solve_p1 solve_p2 part will_submit =
  let day = get_day in
  let input = get_input day in

  let c = Mtime_clock.counter () in
  let answer = (if part == 1 then solve_p1 else solve_p2) input in
  let span = Mtime_clock.count c in

  Printf.printf "Day %d\n%!" day;
  Printf.printf "Part %d:\n%!" part;

  if String.length answer == 0 then print_endline "Missing answer"
  else (
    print_endline answer;
    Format.printf "Benchmark: %a@.\n%!" pp_span span;

    copy answer;
    if will_submit then submit day part answer);

  ()
