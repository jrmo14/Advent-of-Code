open Printf
open Util

let parse input =
  List.map (fun line -> String.to_seq line |> Array.of_seq) input
  |> Array.of_list

let part1 input =
  let rows, cols = (Array.length input, Array.length input.(0)) in

  let check_square row_ix col_ix span =
    if col_ix + span >= cols || row_ix + span >= rows || span == 0 then 0
    else if
      input.(row_ix).(col_ix) == '#'
      && input.(row_ix + span).(col_ix) == '#'
      && input.(row_ix).(col_ix + span) == '#'
      && input.(row_ix + span).(col_ix + span) == '#'
    then 1
    else 0
  in
  let rec check_row row_ix col_ix sum =
    if col_ix >= cols then sum
    else
      let rec inner span sum =
        if col_ix + span >= cols then sum
        else inner (span + 1) (sum + check_square row_ix col_ix span)
      in

      let inner_sum =
        if input.(row_ix).(col_ix) == '#' then inner 1 sum else sum
      in
      check_row row_ix (col_ix + 1) inner_sum
  in
  let rec check row_ix sum =
    if row_ix >= rows then sum else check (row_ix + 1) (check_row row_ix 0 sum)
  in
  check 0 0 |> Option.some

let part2 input =
  let rows, cols = (Array.length input, Array.length input.(0)) in
  let bounds = in_bounds (rows, cols) in
  let getc = array_2d_get input in

  let check_square pt offset =
    let locs =
      List.init 3 (Fun.const pt)
      |> List.fold_left
           (fun (acc, o) _ ->
             let new_offset = mult_pt (1, -1) @@ transpose_pt o in
             (add_pt (List.hd acc) o :: acc, new_offset))
           ([ pt ], offset)
      |> tuple_first |> List.rev
    in
    if locs |> lst_all (fun p -> bounds p && '#' == getc p) then 1 else 0
  in

  let sweep_right (row_ix, col_ix) span check =
    let rec inner (row_off, col_off) sum =
      if col_off == 0 then sum
      else
        inner
          (row_off + 1, col_off - 1)
          (sum + check (row_ix, col_ix) (row_off, col_off))
    in
    inner (0, span) 0
  in

  let rec check_row row_ix col_ix sum =
    if col_ix >= cols then sum
    else
      let rec inner span sum =
        if span >= max (cols - col_ix) (rows - row_ix) then sum
        else
          inner (span + 1) (sum + sweep_right (row_ix, col_ix) span check_square)
      in
      check_row row_ix (col_ix + 1)
        (if input.(row_ix).(col_ix) == '#' then inner 1 sum else sum)
  in
  let rec check row_ix sum =
    if row_ix >= rows then sum else check (row_ix + 1) (check_row row_ix 0 sum)
  in
  check 0 0 |> Option.some

let test_data1 = [ "#...#"; "....."; "....."; "....."; "#...#" ]
let test_data2 = [ "#.#.#"; "....."; "#.#.#"; "....."; "#.#.#" ]
let test_data3 = [ ".#..."; "....#"; "....."; "#...."; "...#." ]

let test_data4 =
  [
    "..#...."; "....#.."; ".#....#"; "...#..."; "#....#."; "..#...."; "....#..";
  ]

let test_data5 = [ "#.###"; ".##.#"; "##.##"; ".#.#."; ".##.#" ]

let test_data6 =
  [
    "#######"; "#######"; "#######"; "#######"; "#######"; "#######"; "#######";
  ]

let%test _ = part1 @@ parse test_data1 = Some 1
let%test _ = part1 @@ parse test_data2 = Some 5
let%test _ = part2 @@ parse test_data1 = Some 1
let%test _ = part2 @@ parse test_data2 = Some 6
let%test _ = part2 @@ parse test_data3 = Some 1
let%test _ = part2 @@ parse test_data4 = Some 6
let%test _ = part2 @@ parse test_data5 = Some 5
let%test _ = part2 @@ parse test_data6 = Some 196

let run input_location =
  let input = read_lines input_location |> parse in
  printf "Day 3\n";
  (match part1 input with
  | Some ans -> printf "Part 1: %d\n" ans
  | None -> print_endline "Part 1 is None");
  match part2 input with
  | Some ans -> printf "Part 2: %d\n" ans
  | None -> print_endline "Part 2 is None"
