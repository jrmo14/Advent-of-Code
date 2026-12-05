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
    if cnt <= 0 then acc else
    inner (acc * base) (cnt - 1)
    in
    inner 1 exp


let lst_sum = List.fold_left ( + ) 0
let lst_prod = List.fold_left ( * ) 1
let lst_all f = List.fold_left (fun acc e -> acc && f e) true

let in_bounds (bound_rows, bound_cols) (pt_rows, pt_cols) =
  pt_rows >= 0 && pt_rows < bound_rows && pt_cols >= 0 && pt_cols < bound_cols

let print_list fmt lst =
  Printf.printf "[%s]\n" @@ String.concat ", " @@ List.map (fun e -> Printf.sprintf "%s" @@ fmt e) lst

let string_of_pt (r, c) = Printf.sprintf "(%d,%d)" r c
let array_2d_get array (row, col) = array.(row).(col)
let transpose_pt (row, col) = (col, row)
let add_pt (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
let mult_pt (x1, y1) (x2, y2) = (x1 * x2, y1 * y2)
