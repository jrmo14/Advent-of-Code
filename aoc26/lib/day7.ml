open Printf
open Util

type location =
  | Absolute of { pt : int * int }
  | Relative of { off : int * int; rel : string }
  | Halfway of { a : string; b : string }

let location_eq a b =
  match (a, b) with
  | Absolute { pt = pta }, Absolute { pt = ptb } -> eq_pt pta ptb
  | Relative { off = offa; rel = rela }, Relative { off = offb; rel = relb } ->
      String.equal rela relb && eq_pt offa offb
  | Halfway { a = a1; b = b1 }, Halfway { a = a2; b = b2 } ->
      String.equal a1 a2 && String.equal b1 b2
  | _ -> false

let string_of_location = function
  | Absolute { pt } -> "Absolute " ^ string_of_pt pt
  | Relative { off; rel } -> sprintf "Relative %s + %s" rel (string_of_pt off)
  | Halfway { a; b } -> sprintf "Between %s %s" a b

let parse_coords coords =
  tuple_of_lst (List.map int_of_string (String.split_on_char ',' coords))

let parse_line line =
  match String.split_on_char ' ' line with
  | [ loc_name; "is"; "at"; coords ] ->
      let pt = parse_coords coords in
      (loc_name, Absolute { pt })
  | [ loc_name; "is"; offset; "from"; rel ] ->
      let off = parse_coords offset in
      (loc_name, Relative { off; rel })
  | [ loc_name; "is"; "between"; a; "and"; b ] -> (loc_name, Halfway { a; b })
  | _ -> raise (Invalid_argument (sprintf "Could not parse: %s" line))

let parse = List.map parse_line

module Graph = struct
  type ('k, 'v) t = {
    fwd : ('k, 'k list) Hashtbl.t;
    bck : ('k, 'k list) Hashtbl.t;
    data : ('k, 'v) Hashtbl.t;
    is_digraph : bool;
  }

  let create ?(is_digraph = true) size =
    {
      fwd = Hashtbl.create size;
      bck = Hashtbl.create size;
      data = Hashtbl.create size;
      is_digraph;
    }

  let outgoing g n = Hashtbl.find_opt g.fwd n |> Option.value ~default:[]
  let incoming g n = Hashtbl.find_opt g.bck n |> Option.value ~default:[]
  let get_data g n = Hashtbl.find_opt g.data n
  let set_data g n d = Hashtbl.replace g.data n d
  let add_node g n d = Hashtbl.replace g.data n d
  let has_node g n = Hashtbl.mem g.data n
  let node_count g = Hashtbl.length g.data
  let nodes g = Hashtbl.to_seq_keys g.data

  let remove_node g n =
    let old_data = Hashtbl.find g.data n in
    incoming g n
    |> List.iter (fun i ->
        Hashtbl.replace g.fwd i
          (Hashtbl.find_opt g.fwd i |> Option.value ~default:[]
          |> List.filter (fun o -> o != n)));
    outgoing g n
    |> List.iter (fun i ->
        Hashtbl.replace g.bck i
          (Hashtbl.find_opt g.bck i |> Option.value ~default:[]
          |> List.filter (fun o -> o != n)));
    Hashtbl.remove g.data n;
    Hashtbl.remove g.fwd n;
    Hashtbl.remove g.bck n;
    old_data

  let add_edge ?(default_data = []) g src sink =
    if not (Hashtbl.mem g.data src) then Hashtbl.replace g.data src default_data;
    if not (Hashtbl.mem g.data sink) then
      Hashtbl.replace g.data sink default_data;
    Hashtbl.replace g.fwd src
      (sink :: (Hashtbl.find_opt g.fwd src |> Option.value ~default:[])
      |> uniq_lst);
    if not g.is_digraph then
      Hashtbl.replace g.bck sink
        (src :: (Hashtbl.find_opt g.bck sink |> Option.value ~default:[])
        |> uniq_lst)

  let toposort graph =
    let visit_map = Hashtbl.create (node_count graph) in
    let rec inner node =
      if Hashtbl.mem visit_map node then []
      else (
        Hashtbl.replace visit_map node ();
        List.fold_left
          (fun acc nd -> acc @ inner nd)
          [ node ] (outgoing graph node))
    in
    List.fold_left
      (fun acc n -> inner n @ acc)
      []
      (Hashtbl.to_seq_keys graph.data |> List.of_seq)

  let render g render_node render_edge =
    let render_edges e =
      "\t"
      ^ (Seq.map
           (fun (n, out) ->
             List.map (fun o -> render_edge n o) out |> String.concat "\n\t")
           e
        |> List.of_seq |> String.concat "\n\t")
    in

    sprintf "digraph {\n\t%s\n\t%s\n}"
      (Hashtbl.to_seq g.data
      |> Seq.map (fun (k, v) -> render_node k v)
      |> List.of_seq |> String.concat "\n")
      (render_edges (Hashtbl.to_seq g.fwd)
      ^ if g.is_digraph then "\n" ^ render_edges (Hashtbl.to_seq g.bck) else ""
      )
end

let mk_g input =
  let graph = Graph.create ~is_digraph:false (List.length input) in
  List.iter
    (function
      | node, Absolute pt ->
          Graph.set_data graph node
            (Absolute pt
            :: (Graph.get_data graph node |> Option.value ~default:[]))
      | node, Relative { rel; off } ->
          Graph.set_data graph node
            (Relative { rel; off }
            :: (Graph.get_data graph node |> Option.value ~default:[]));
          Graph.add_edge graph rel node
      | node, Halfway { a; b } ->
          Graph.set_data graph node
            (Halfway { a; b }
            :: (Graph.get_data graph node |> Option.value ~default:[]));
          Graph.add_edge graph a node;
          Graph.add_edge graph b node)
    input;
  graph

let write_graph g fname =
  let render_node k v =
    let is_abs_pt graph n =
      List.fold_left
        (fun acc el -> match el with Absolute { pt } -> Some pt | _ -> acc)
        None
        (Graph.get_data graph n |> Option.value ~default:[])
      |> Option.is_some
    in
    sprintf "%s [label=\"%s:\\l\t%s\\l\",fillcolor=%s,style=filled]" k k
      (List.map string_of_location v |> String.concat "\\l\t")
      (if is_abs_pt g k then "darkseagreen1"
       else if 0 == List.length (Graph.get_data g k |> Option.value ~default:[])
       then "firebrick1"
       else "none")
  in
  let render_edge = sprintf "%s -> %s" in
  let oc = open_out fname in
  fprintf oc "%s" (Graph.render g render_node render_edge);
  flush oc;
  close_out oc

let make_graph input =
  let fwd_edge_map = Hashtbl.create (List.length input) in
  let bck_edge_map = Hashtbl.create (List.length input) in
  let make_edge src sink =
    Hashtbl.replace fwd_edge_map src
      (sink :: (Hashtbl.find_opt fwd_edge_map src |> Option.value ~default:[]));
    Hashtbl.replace bck_edge_map sink
      (src :: (Hashtbl.find_opt bck_edge_map sink |> Option.value ~default:[]))
  in
  List.iter
    (fun (node, cmd) ->
      match cmd with
      | Absolute _ ->
          Hashtbl.replace fwd_edge_map node
            (Option.value ~default:[] @@ Hashtbl.find_opt fwd_edge_map node)
      | Relative { rel; _ } -> make_edge rel node
      | Halfway { a; b } ->
          make_edge a node;
          make_edge b node)
    input;
  Hashtbl.of_seq
    (List.map
       (fun (node, cmd) ->
         ( node,
           (cmd, Hashtbl.find_opt fwd_edge_map node |> Option.value ~default:[])
         ))
       input
    |> List.to_seq)

let toposort graph get_outgoing start_nodes =
  let visit_map = Hashtbl.create (Hashtbl.length graph) in
  let rec inner cur_node =
    if Hashtbl.mem visit_map cur_node then []
    else (
      Hashtbl.replace visit_map cur_node ();
      List.fold_left
        (fun acc nd -> acc @ inner nd)
        [ cur_node ]
        (get_outgoing (Hashtbl.find graph cur_node)))
  in
  List.fold_left (fun acc n -> inner n @ acc) [] start_nodes

exception OutOfOrder of string

let part1 ?(tgt = "SHOVEL") input =
  let graph = make_graph input in
  let start_nodes =
    List.filter_map
      (fun (n, l) -> match l with Absolute _ -> Some n | _ -> None)
      input
  in
  let topo_order = toposort graph tuple_second start_nodes in

  (* Ignore nodes which are uncertain *)
  let get_pt pt =
    match Hashtbl.find_opt graph pt with
    | Some (Absolute { pt }, e) -> Some pt
    | _ -> None
  in

  (* Ignore nodes which are uncertain *)
  let process_node (node, (loc, edges)) =
    match loc with
    | Absolute _ -> ()
    | Relative { off; rel } -> (
        match get_pt rel with
        | Some rel ->
            Hashtbl.replace graph node (Absolute { pt = add_pt rel off }, edges)
        | None -> ())
    | Halfway { a; b } -> (
        match (get_pt a, get_pt b) with
        | Some a, Some b ->
            Hashtbl.replace graph node
              (Absolute { pt = div_pt (add_pt a b) 2 }, edges)
        | _ -> ())
  in
  List.map (fun n -> (n, Hashtbl.find graph n)) topo_order
  |> List.iter process_node;
  get_pt tgt

let print_stats graph =
  printf "GRAPH STATS:\n";
  printf "Nodes: %d\n" @@ Graph.node_count graph;
  printf "Nodes with location: %d\n"
    (Graph.nodes graph
    |> Seq.fold_left
         (fun acc n ->
           if
             Graph.get_data graph n |> Option.value ~default:[]
             |> List.find_opt (function Absolute _ -> true | _ -> false)
             |> Option.is_some
           then acc + 1
           else acc)
         0);
  printf "\n\n";
  ()

let part2 input =
  let graph = mk_g input in
  print_stats graph;
  write_graph graph "orig.dot";

  let rewrite_loc retire replace = function
    | Relative { off; rel } when String.equal rel retire ->
        Relative { off; rel = replace }
    | Halfway { a; b } when String.equal a retire -> Halfway { a = replace; b }
    | Halfway { a; b } when String.equal b retire -> Halfway { a; b = replace }
    | loc -> loc
  in

  let merge_nodes graph a b =
    let b_out = Graph.outgoing graph b in
    let b_in = Graph.incoming graph b in
    let rewrite_data =
      List.iter (fun other ->
          Graph.set_data graph other
            (Graph.get_data graph other |> Option.value ~default:[]
            |> List.map (rewrite_loc b a)))
    in
    rewrite_data b_out;
    rewrite_data b_in;
    let b_data = Graph.remove_node graph b in
    List.iter (fun tgt -> if tgt != a then Graph.add_edge graph a tgt) b_out;
    List.iter (fun src -> if src != a then Graph.add_edge graph src a) b_in;
    Graph.set_data graph a
      (uniq_lst ((Graph.get_data graph a |> Option.value ~default:[]) @ b_data));
    a
  in
  let get_abs_pt graph n =
    List.fold_left
      (fun acc el -> match el with Absolute { pt } -> Some pt | _ -> acc)
      None
      (Graph.get_data graph n |> Option.value ~default:[])
  in

  let propagate graph n =
    match get_abs_pt graph n with
    | None -> (
        let x =
          List.find_map
            (function
              | Relative { off; rel } ->
                  get_abs_pt graph rel
                  |> Option.map (fun abs_pt -> add_pt off abs_pt)
              | Halfway { a; b } ->
                  Option.fold ~none:None
                    ~some:(fun a ->
                      Option.map
                        (fun b -> div_pt (add_pt a b) 2)
                        (get_abs_pt graph b))
                    (get_abs_pt graph a)
              | _ -> None)
            (Graph.get_data graph n |> Option.value ~default:[])
        in
        match x with
        | Some pt ->
            printf "Propagating %s to have location %s\n" n (string_of_pt pt);
            Graph.set_data graph n
              (uniq_lst
                 (Absolute { pt }
                 :: (Graph.get_data graph n |> Option.value ~default:[])))
        | None -> ())
    | _ -> ()
  in

  let is_rel_to_cur n = function
    | Relative { off; rel } when String.equal rel n -> true
    | _ -> false
  in

  let get_relative_nodes n =
    Graph.outgoing graph n
    |> List.filter_map (fun child ->
        let rel_n = is_rel_to_cur n in
        let data = Graph.get_data graph child |> Option.value ~default:[] in
        if lst_any rel_n data then Some (child, List.filter rel_n data)
        else None)
  in
  (* Re-write graph s.t.
  Any node with `Absolute` position and `Relative` position,
  update the position of the `Relative` node w.r.t the Absolute node *)
  let is_rel_flip_cand node =
    Graph.get_data graph node |> Option.value ~default:[]
    |> List.fold_left
         (fun (found, lst) loc ->
           match loc with
           | Relative { off; rel } -> (found, (off, rel) :: lst)
           | Absolute { pt } -> (Some pt, lst)
           | _ -> (found, lst))
         (None, [])
  in

  let flip_relative_nodes graph n =
    let is_cand, updates = is_rel_flip_cand n in
    match is_cand with
    | Some pt ->
        List.iter
          (fun (off, rel) ->
            let old_data =
              Graph.get_data graph rel |> Option.value ~default:[]
            in
            let new_pt = add_pt pt (mult_pt (-1, -1) off) in
            Graph.set_data graph rel
              (uniq_lst (Absolute { pt = new_pt } :: old_data)))
          updates
    | _ -> ()
  in
  (* Re-write graph working in topo order s.t
  Nodes with out-degree > 1 and
  descendants with identical `Relative` locations are joined together *)
  let merge_relative_synonyms graph n =
    if not (Graph.has_node graph n) then ()
    else
      let merge_groups =
        List.concat_map
          (fun (n, d) -> List.map (fun el -> (n, el)) d)
          (get_relative_nodes n)
        |> group_by (function
          | _, Relative { off; _ } -> off
          | s, loc ->
              raise
                (Invalid_argument
                   (sprintf "not possible: %s: %s" s (string_of_location loc))))
      in
      List.iteri
        (fun i grp ->
          if 1 < List.length grp then
            let _ =
              List.fold_left
                (fun acc (itm, _) -> merge_nodes graph acc itm)
                (tuple_first @@ List.hd grp)
                (List.tl grp)
            in
            ())
        merge_groups;
      ()
  in

  (* Re-write graph s.t.
  Node `A` with in-degree 0 and descendant `B` relative to `A` by `offset` becomes
  Node `A` with in-degree 1 and ancestor `B` where `A` is relative to `B` by `-offset` *)

  (* Re-write graph s.t.
  Node `A` with indegree >= 2 where 2 of it's clauses are of the form [Between `B` `C`; Between `B`; `D`]
  Merge nodes `C` and `D`
  *)

  (* Re-write graph s.t
  Node `A` is between nodes `B` and `C` when `A` and `B` have concrete locations,
  deduce the location of `C` and remove `Between` clause
  *)
  let passes = [ propagate; flip_relative_nodes; merge_relative_synonyms ] in

  List.iter
    (fun pass ->
      print_stats graph;
      List.iter (pass graph) (Graph.toposort graph))
    passes;

  print_stats graph;
  write_graph graph "one_pass.dot";
  None

let test_data =
  [
    "A is at 10606,13707";
    "B is +17,-161 from A";
    "C is -91,+60 from D";
    "E is at 10379,13888";
    "G is +0,-0 from H";
    "SHOVEL is between F and C";
    "F is at 9960,13817";
    "D is between E and B";
  ]

let%test _ = part1 @@ parse test_data = Some (10185, 13797)
let%test _ = part2 @@ parse test_data = None

let run input_location =
  let input = read_lines input_location |> parse in
  printf "Day 7\n";
  (match part1 input with
  | Some ans -> printf "Part 1: %s\n" (string_of_pt ans)
  | None -> print_endline "Part 1 is None");
  match part2 input with
  | Some ans -> printf "Part 2: %s\n" (string_of_pt ans)
  | None -> print_endline "Part 2 is None"
