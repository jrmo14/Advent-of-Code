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

let bfs graph start get_time set_time =
  let update_neighbors depth node =
    Hashtbl.find graph node
    |> List.filter (fun n ->
        let time = get_time n in
        if time > depth then (
          set_time n depth;
          true)
        else false)
  in
  let rec inner depth cur_nodes =
    if 0 == List.length cur_nodes then ()
    else
      inner (depth + 1)
        (List.flatten @@ List.map (update_neighbors depth) cur_nodes)
  in
  inner 0 [ start ]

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
      bfs graph start get_time set_time)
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

let part2 ?(known_pts = [ (47, 30); (29, 59); (56, 35) ])
    ?(measure_points = [ 2026; 1; 2; 3 ]) graph =
  (*Grab _a_ corner does not matter which*)
  let corner =
    Hashtbl.to_seq graph
    |> Seq.filter_map (fun (src, sinks) ->
        if 2 == List.length sinks then Some src else None)
    |> List.of_seq |> List.hd
  in
  (* Edge nodes are nodes that have <=3 neighbors *)
  let rec build_edge prev cur acc =
    let neigh_count n = List.length @@ Hashtbl.find graph n in
    if 2 == neigh_count cur then cur :: acc
    else
      let nxt =
        Hashtbl.find graph cur
        |> List.filter (fun neigh -> neigh != prev && 4 > neigh_count neigh)
        |> List.hd
      in
      build_edge cur nxt (cur :: acc)
  in
  let get_edges corner =
    Hashtbl.find graph corner
    |> List.map (fun n -> build_edge corner n [ corner ])
  in
  (* Get the two edges associated with the corner we've selected *)
  let edges = get_edges corner in
  let measured_distances =
    Hashtbl.to_seq_keys graph
    |> Seq.map (fun k ->
        (k, Array.init (List.length measure_points) (Fun.const max_int)))
    |> Hashtbl.of_seq
  in
  (* Treat the two edges as our references and establish _a_ coordinate system *)
  List.iteri
    (fun idx node ->
      let get_time node = (Hashtbl.find measured_distances node).(idx) in
      let set_time node time =
        (Hashtbl.find measured_distances node).(idx) <- time
      in
      bfs graph node get_time set_time)
    measure_points;
  let tuple_of_lst = function
    | [ a; b ] -> (a, b)
    | _ -> raise (Invalid_argument "Cannot make binary tuple")
  in
  (* Find distance to closest node in each edge for the nodes we care about, this is our coordinate in the reference system *)
  let measure_coords =
    List.mapi
      (fun ix m_pt ->
        tuple_of_lst
        @@ List.map
             (fun edge ->
               (Hashtbl.find measured_distances
                  (lst_min
                     ~key:(fun e -> (Hashtbl.find measured_distances e).(ix))
                     edge)).(ix))
             edges)
      measure_points
  in
  let sample_coords = List.hd measure_coords in
  let corner_coords = List.tl measure_coords in
  (* Convert from points in space to vectors that we can flip around without any other reference *)
  let make_vectors coords_lst =
    List.tl coords_lst
    |> List.map (fun pt -> add_pt pt (mult_pt (-1, -1) (List.hd coords_lst)))
  in

  let known_vectors = make_vectors known_pts in
  let corner_vectors = make_vectors corner_coords in
  let sample_vector =
    List.hd @@ make_vectors [ List.hd corner_coords; sample_coords ]
  in
  (*
    Linear algebra is hard, and we're in for a wold of pain if the rotations aren't 90 degree 
    Just swap and negate to handle flipping instead *)
  let flip_x (x, y) = (-x, y) in
  let flip_y (x, y) = (x, -y) in
  let swap (x, y) = (y, x) in
  (* Find the permutation where the vectors are the same *)
  let permutation =
    [
      Fun.id;
      flip_x;
      flip_y;
      Fun.compose flip_x flip_y;
      swap;
      Fun.compose swap flip_x;
      Fun.compose swap flip_y;
      Fun.compose swap (Fun.compose flip_x flip_y);
    ]
    |> List.find (fun perm ->
        lst_zip known_vectors (corner_vectors |> List.map perm)
        |> lst_all (fun ((x1, y1), (x2, y2)) -> x1 == x2 && y1 == y2))
  in
  (* Apply the permutation to the query vector and add the provided reference point's coordinates
      to map our query point into the answer's space *)
  add_pt (List.hd known_pts) (permutation sample_vector) |> Option.some

let test_data = [ "7-8"; "6-9,8"; "1-4,6"; "5-7,6,2"; "9-2,4"; "3-1"; "8-3" ]
let%test _ = part1 @@ parse test_data = Some 6

let run input_location =
  let input = read_lines input_location |> parse in
  printf "Day 6\n";
  (match part1 input with
  | Some ans -> printf "Part 1: %d\n" ans
  | None -> print_endline "Part 1 is None");
  match part2 input with
  | Some ans -> printf "Part 2: %s\n" (string_of_pt ans)
  | None -> print_endline "Part 2 is None"
