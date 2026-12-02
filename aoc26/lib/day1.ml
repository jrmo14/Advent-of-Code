open Printf
open Util

let parse input = List.map int_of_string input
let top_k cmp lst v = List.tl (List.sort cmp (v :: lst))

let general cmp len init input =
  let count = Hashtbl.create 0 in
  List.iter
    (fun el ->
      Hashtbl.replace count el
        (1 + Option.value ~default:0 (Hashtbl.find_opt count el)))
    input;
  Hashtbl.fold (fun k v acc -> top_k cmp acc (k, v)) count (List.init len init)
  |> List.fold_left (fun acc (e, _) -> acc * e) 1
  |> Option.some

let count_cmp (_, v1) (_, v2) = v1 - v2
let part1 = general count_cmp 3 (Fun.const (1, 0))
let part2 = general (Fun.flip count_cmp) 3 (Fun.const (1, max_int))

let test_data =
  [
    "57";
    "57";
    "55";
    "57";
    "76";
    "78";
    "57";
    "45";
    "43";
    "78";
    "43";
    "76";
    "43";
    "78";
    "57";
    "45";
    "57";
    "76";
    "43";
    "43";
    "76";
  ]

let%test _ = part1 @@ parse test_data = Some 186276
let%test _ = part2 @@ parse test_data = Some 193050

let run input_location =
  let input = read_lines input_location |> parse in
  printf "Day 1\n";
  (match part1 input with
  | Some ans -> printf "Part 1: %d\n" ans
  | None -> print_endline "Part 1 is None");
  match part2 input with
  | Some ans -> printf "Part 2: %d\n" ans
  | None -> print_endline "Part 2 is None"
