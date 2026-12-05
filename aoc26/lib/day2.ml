open Printf
open Util

type waypoint = Red | Orange | Yellow | Green | Blue | Violet

let waypoint_of_char = function
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | _ -> raise (Invalid_argument "Invalid character for waypiont")

let int_of_waypoint = function
  | Red -> 0
  | Orange -> 1
  | Yellow -> 2
  | Green -> 3
  | Blue -> 4
  | Violet -> 5

let waypoint_order = [ Red; Orange; Yellow; Green; Blue; Violet ]

let compute_waypoint_delta cur other =
  let cur = int_of_waypoint cur in
  let other = int_of_waypoint other in
  let delta = other - cur in
  if delta == 0 then 6 else if delta < 0 then 6 + delta else delta

let parse input =
  List.concat
  @@ List.map
       (fun s -> String.to_seq s |> Seq.map waypoint_of_char |> List.of_seq)
       input

let part1 input =
  List.fold_left
    (fun (pos, dist) el -> (el, dist + compute_waypoint_delta pos el))
    (Red, 0) input
  |> tuple_second |> Option.some

let part2 input =
  let counts = build_counter input in
  List.hd waypoint_order :: (List.rev @@ List.tl waypoint_order)
  |> List.fold_left
       (fun (cur, sum) color ->
         let delta = compute_waypoint_delta cur color in
         match Hashtbl.find_opt counts color with
         | Some count -> (color, sum + delta + (6 * (count - 1)))
         | _ -> (cur, sum))
       (Red, 0)
  |> tuple_second |> Option.some

let test_data = [ "roygbv" ]
let test_data1 = [ "rybryb" ]
let test_data2 = [ "vrvbvg" ]
let test_data3 = [ "groovyyoyo" ]
let test_data4 = [ "roygbvroygbvroygbv" ]
let%test _ = part1 @@ parse test_data = Some 11
let%test _ = part2 @@ parse test_data1 = Some 32
let%test _ = part2 @@ parse test_data2 = Some 33
let%test _ = part2 @@ parse test_data3 = Some 55
let%test _ = part2 @@ parse test_data4 = Some 103

let run input_location =
  let input = read_lines input_location |> parse in
  printf "Day 2\n";
  (match part1 input with
  | Some ans -> printf "Part 1: %d\n" ans
  | None -> print_endline "Part 1 is None");
  match part2 input with
  | Some ans -> printf "Part 2: %d\n" ans
  | None -> print_endline "Part 2 is None"
