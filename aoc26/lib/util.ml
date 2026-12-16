let read_lines filename =
  let lines = ref [] in
  let chan = open_in filename in
  try
    while true do
      lines := input_line chan :: !lines
    done;
    !lines
  with End_of_file ->
    close_in chan;
    List.rev !lines

let tuple_first (a, b) = a
let tuple_second (a, b) = b

let build_counter lst =
  let counts = Hashtbl.create 0 in
  List.iter
    (fun itm ->
      Hashtbl.replace counts itm
        (1 + Option.value ~default:0 (Hashtbl.find_opt counts itm)))
    lst;
  counts

let pow base exp =
  let rec inner acc cnt =
    if cnt <= 0 then acc else inner (acc * base) (cnt - 1)
  in
  inner 1 exp

let tuple_of_lst = function
  | [ a; b ] -> (a, b)
  | _ ->
      raise
        (Invalid_argument "Cannot make binary tuple from list with length != 2")

let lst_sum = List.fold_left ( + ) 0
let lst_prod = List.fold_left ( * ) 1
let lst_zip a b = Seq.zip (List.to_seq a) (List.to_seq b) |> List.of_seq
let lst_all f = List.fold_left (fun acc e -> acc && f e) true
let lst_any f = List.fold_left (fun acc e -> acc || f e) false

let lst_min ?(key = Fun.id) lst =
  let init = List.hd lst in
  let itms = List.tl lst in
  List.fold_left (fun acc e -> if key acc > key e then e else acc) init itms

let lst_max ?(key = Fun.id) lst =
  let init = List.hd lst in
  let itms = List.tl lst in
  List.fold_left (fun acc e -> if key acc < key e then e else acc) init itms

let in_bounds (bound_rows, bound_cols) (pt_rows, pt_cols) =
  pt_rows >= 0 && pt_rows < bound_rows && pt_cols >= 0 && pt_cols < bound_cols

let print_list fmt lst =
  Printf.printf "[%s]\n" @@ String.concat ", "
  @@ List.map (fun e -> Printf.sprintf "%s" @@ fmt e) lst

let string_of_pt (r, c) = Printf.sprintf "(%d,%d)" r c
let array_2d_get array (row, col) = array.(row).(col)
let transpose_pt (row, col) = (col, row)
let eq_pt (x1, y1) (x2, y2) = x1 == x2 && y1 == y2
let add_pt (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
let mult_pt (x1, y1) (x2, y2) = (x1 * x2, y1 * y2)
let div_pt (x1, y1) d = (x1 / d, y1 / d)

let group_by key lst =
  let groups = Hashtbl.create 0 in
  List.iter
    (fun itm ->
      let k = key itm in
      Hashtbl.replace groups k
        (itm :: (Hashtbl.find_opt groups k |> Option.value ~default:[])))
    lst;
  Hashtbl.to_seq_values groups |> List.of_seq

let uniq_lst lst =
  List.to_seq lst
  |> Seq.map (fun i -> (i, ()))
  |> Hashtbl.of_seq |> Hashtbl.to_seq_keys |> List.of_seq
