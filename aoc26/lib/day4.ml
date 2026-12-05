open Printf
open Util

type color = Red | Orange | Yellow | Green | Blue | Violet | Unknown

let color_of_char = function
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | _ -> Unknown

let string_of_color = function
  | Red -> "Red"
  | Orange -> "Orange"
  | Yellow -> "Yellow"
  | Green -> "Green"
  | Blue -> "Blue"
  | Violet -> "Violet"
  | Unknown -> "Unknown"

let nxt_color = function
  | Red -> Orange
  | Orange -> Yellow
  | Yellow -> Green
  | Green -> Blue
  | Blue -> Violet
  | Violet | Unknown -> Red

let parse input =
  List.map
    (fun s -> s |> String.to_seq |> Seq.map color_of_char |> List.of_seq)
    input

let check_code barcode insts =
  let prg = List.to_seq insts |> Seq.cycle in
  Seq.zip (List.to_seq barcode) prg
  |> Seq.fold_left
       (fun acc (b, i) -> acc && (b == Unknown || b == i) && i <> Unknown)
       true

(* Treat as base 6 number - ish *)
let incr_color_code barcode prg =
  let rec inner barcode prg =
    match (barcode, prg) with
    | b :: brem, p :: prem when b == Unknown ->
        let nprg, carry = inner brem prem in
        let n_p = nxt_color p in
        if carry then (n_p :: nprg, n_p == Red) else (p :: nprg, false)
    | b :: brem, p :: prem ->
        let nprg, carry = inner brem prem in
        (p :: nprg, carry)
    | _ -> ([], true)
  in
  let code, carry = inner barcode prg in
  (code, carry)

let rec init_prg barcode len =
  match barcode with
  | b :: rem when len > 0 ->
      (*Init to red to prevent immediate roll over*)
      (if b == Unknown then Red else b) :: init_prg rem (len - 1)
  | _ -> []

let rec compute_barcode barcode code =
  if check_code barcode code then Some code
  else
    let new_code, carry = incr_color_code barcode code in
    if carry then None else compute_barcode barcode new_code

(* Old n^2 algo *)
let compute_barcode_old barcode =
  let rec outer code_size =
    if code_size >= List.length barcode then code_size
    else
      let code = init_prg barcode code_size in
      match compute_barcode barcode code with
      | Some c -> List.length c
      | None -> outer (code_size + 1)
  in
  outer 1

(* We zoomin now *)
let check_chunks_align barcode size =
  let arr = Array.init size (Fun.const Unknown) in
  let rec inner ix = function
    | [] -> true
    | b :: rem ->
        if arr.(ix) == Unknown || arr.(ix) == b || b == Unknown then (
          if b != Unknown then arr.(ix) <- b else ();
          (inner [@tailcall]) ((ix + 1) mod size) rem)
        else false
  in
  inner 0 barcode

let solve_barcode barcode =
  let max_sz = List.length barcode in
  let rec inner size =
    if size >= max_sz || check_chunks_align barcode size then size
    else inner (size + 1)
  in
  let size = inner 1 in
  size

let part1 input = List.map solve_barcode input |> lst_sum |> Option.some
let part2 input = solve_barcode @@ List.concat input |> Option.some

let test_data =
  [ "rgbrgbrgbr"; "?rv"; "o??v???y"; "??bg?v??"; "??b?????"; "???" ]

let test_data2 =
  [
    "rro??";
    "?g";
    "?g???";
    "??r?????";
    "??g?";
    "??";
    "yy?v?o";
    "???v";
    "b?g??";
    "?y??v?or";
    "????r?o";
    "??";
    "?????";
    "?r??v?r";
  ]

let%test _ = part1 @@ parse test_data = Some 16
let%test _ = part2 @@ parse test_data2 = Some 16

let run input_location =
  let input = read_lines input_location |> parse in
  printf "Day 4\n";
  (match part1 input with
  | Some ans -> printf "Part 1: %d\n" ans
  | None -> print_endline "Part 1 is None");
  match part2 input with
  | Some ans -> printf "Part 2: %d\n" ans
  | None -> print_endline "Part 2 is None"
