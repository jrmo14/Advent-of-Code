open Aoc26

let day = ref (-1)
let latest = ref false

let speclist =
  [
    ("--day", Arg.Set_int day, "Run a specific day");
    ("--latest", Arg.Set latest , "Run the latest day");
  ]

let rec nth n = function
  | x :: rem -> if n == 0 then x else nth (n - 1) rem
  | _ -> raise (Invalid_argument "Not enough values")

let exec_day day path =
  let start = Sys.time () in
  day path;
  Printf.printf "Execution time: %fs\n" (Sys.time () -. start)

let () =
  Arg.parse speclist (fun _ -> ()) "";
  let days = [ Day1.run; Day2.run; Day3.run; Day4.run; Day5.run ; Day6.run; Day7.run] in
  if !day > 0 then
    let r = nth (!day - 1) days in
    exec_day r ("res/day" ^ string_of_int !day)
  else if !latest then
    exec_day (List.hd @@ List.rev days) ("res/day" ^ string_of_int @@ List.length days)
  else
    let start = Sys.time () in
    List.iteri
      (fun i x ->
        let path = "res/day" ^ string_of_int (1 + i) in
        exec_day x path)
      days;
    Printf.printf "Total time: %fs\n" (Sys.time () -. start);
    ()
