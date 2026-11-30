open Printf
open Util

let parse input = List.map int_of_string input
let top_k cmp lst v = List.tl (List.sort cmp (v :: lst))

let part1 input =
  let count = Hashtbl.create 0 in
  List.iter
    (fun el ->
      Hashtbl.replace count el
        (1 + match Hashtbl.find_opt count el with Some v -> v | None -> 0))
    input;
  let top3 = top_k (fun (k1, v1) (k2, v2) -> v1 - v2) in
  Some
    (Hashtbl.fold
       (fun k v acc -> top3 acc (k, v))
       count
       [ (0, 0); (0, 0); (0, 0) ]
    |> List.fold_left (fun acc (e, _) -> acc * e) 1)

let part2 input =
  let count = Hashtbl.create 0 in
  List.iter
    (fun el ->
      Hashtbl.replace count el
        (1 + match Hashtbl.find_opt count el with Some v -> v | None -> 0))
    input;
  let top3 = top_k (fun (k1, v1) (k2, v2) -> v2 - v1) in
  Some
    (Hashtbl.fold
       (fun k v acc -> top3 acc (k, v))
       count
       [ (0, max_int); (0, max_int); (0, max_int) ]
    |> List.fold_left (fun acc (e, _) -> acc * e) 1)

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
