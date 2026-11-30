open Aoc26


let day = ref (-1)
let speclist = [ ("--day", Arg.Set_int day, "Run a specific day") ]

let rec nth n = function
| x :: rem -> if n == 0 then x else nth (n -1 ) rem
| _ -> raise (Invalid_argument "Not enough values")


let exec_day day path =
  let start = Sys.time () in
  day path;
  Printf.printf "Execution time: %fs\n" (Sys.time () -. start)


let () =
  Arg.parse speclist ( fun _ -> () ) "";
  let days = [Day1.run ] in
  if !day > 0 then
    let r = nth (!day - 1) days in
    exec_day r ("res/day" ^ string_of_int !day)
    else
    List.iteri (fun i x -> let path = "res/day" ^ string_of_int (1 + i) in exec_day x path) days;
()
