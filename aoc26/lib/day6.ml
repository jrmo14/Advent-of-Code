open Printf
open Util

let parse_line line =
  match String.split_on_char '-' line with
  | [ src; sinks ] ->
      ( int_of_string src,
        String.split_on_char ',' sinks |> List.map int_of_string )
  | _ -> raise (Invalid_argument (sprintf "Could not parse %s" line))

let make_edge graph src dst =
  Hashtbl.replace graph src
    (dst :: Option.value ~default:[] (Hashtbl.find_opt graph src))

let parse input =
  let graph = Hashtbl.create 0 in
  List.iter
    (fun line ->
      let src, sinks = parse_line line in
      List.iter
        (fun sink ->
          make_edge graph src sink;
          make_edge graph sink src)
        sinks)
    input;
  graph

let dfs graph start get_time set_time =
  let rec inner cur_node depth =
    if depth < get_time cur_node then (
      set_time cur_node depth;
      List.iter
        (fun neigh -> inner neigh (depth + 1))
        (Hashtbl.find graph cur_node))
    else ()
  in
  inner start 0

let part1 graph =
  let corners =
    Hashtbl.to_seq graph
    |> Seq.filter_map (fun (src, sinks) ->
        if 2 == List.length sinks then Some src else None)
    |> List.of_seq
  in
  let visit_times =
    Hashtbl.to_seq_keys graph
    |> Seq.map (fun k ->
        (k, Array.init (List.length corners) (Fun.const max_int)))
    |> Hashtbl.of_seq
  in
  List.iteri
    (fun i start ->
      let get_time node = (Hashtbl.find visit_times node).(i) in
      let set_time node time = (Hashtbl.find visit_times node).(i) <- time in
      dfs graph start get_time set_time)
    corners;
  let all_eq arr =
    Array.fold_left
      (fun (valid, v) el -> (valid && v == el, v))
      (true, arr.(0))
      arr
    |> tuple_first
  in
  Hashtbl.to_seq visit_times
  |> Seq.find_map (fun (node, times) ->
      if all_eq times then Some node else None)

let part2 _input = None
let test_data = []
let%test _ = part1 @@ parse test_data = Some 0
let%test _ = part2 @@ parse test_data = Some 0

let run input_location =
  let input = read_lines input_location |> parse in
  printf "Day 6\n";
  (match part1 input with
  | Some ans -> printf "Part 1: %d\n" ans
  | None -> print_endline "Part 1 is None");
  match part2 input with
  | Some ans -> printf "Part 2: %d\n" ans
  | None -> print_endline "Part 2 is None"
