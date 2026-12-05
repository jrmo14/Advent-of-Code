open Printf
open Util

type digit =
  | Zero
  | One
  | Two
  | Three
  | Four
  | Five
  | Six
  | Seven
  | Eight
  | Nine

let digit_of_char = function
  | '0' -> Zero
  | '1' -> One
  | '2' -> Two
  | '3' -> Three
  | '4' -> Four
  | '5' -> Five
  | '6' -> Six
  | '7' -> Seven
  | '8' -> Eight
  | '9' -> Nine
  | c -> raise (Invalid_argument (sprintf "Cannot parse %c to a digit" c))

let int_of_digits =
  let rec inner acc = function
    | x :: rem ->
        (inner [@tailcall])
          ((acc * 10)
          +
          match x with
          | Zero -> 0
          | One -> 1
          | Two -> 2
          | Three -> 3
          | Four -> 4
          | Five -> 5
          | Six -> 6
          | Seven -> 7
          | Eight -> 8
          | Nine -> 9)
          rem
    | [] -> acc
  in
  inner 0

let digits_of_int v =
  let rec inner acc num =
    if num == 0 then acc
    else
      let n =
        match num mod 10 with
        | 0 -> Zero
        | 1 -> One
        | 2 -> Two
        | 3 -> Three
        | 4 -> Four
        | 5 -> Five
        | 6 -> Six
        | 7 -> Seven
        | 8 -> Eight
        | 9 -> Nine
        | v ->
            raise
              (Invalid_argument (sprintf "imposible when mod 10 yet got %d" v))
      in
      inner (n :: acc) (num / 10)
  in
  if v == 0 then [ Zero ] else inner [] v

type op =
  | Digit of digit
  | Mult of digit
  | Div of digit
  | Conv of { src : digit; dst : digit }
  | Oct
  | Bksp

let op_of_string s =
  let s =
    String.sub s 1 (String.length s - 2) |> String.to_seq |> List.of_seq
  in
  match s with
  | [ '0' .. ':' ] -> Digit (digit_of_char @@ List.hd s)
  | [ '/'; '0' .. ':' ] -> Div (digit_of_char @@ List.nth s 1)
  | [ '*'; '0' .. ':' ] -> Mult (digit_of_char @@ List.nth s 1)
  | [ '0' .. ':'; '-'; '>'; '0' .. ':' ] ->
      Conv
        {
          src = digit_of_char @@ List.hd s;
          dst = digit_of_char @@ List.nth s 3;
        }
  | [ 'o'; 'c'; 't' ] -> Oct
  | [ 'b'; 'k'; 's'; 'p' ] -> Bksp
  | c ->
      raise
        (Invalid_argument
           (sprintf "Not a command %s" (List.to_seq c |> String.of_seq)))

let int_to_oct_digits num =
  let rec find_max_pow p =
    if num / pow 8 p == 0 then p - 1 else find_max_pow (p + 1)
  in
  if num < 8 then digits_of_int num
  else
    let max_pow = find_max_pow 0 in
    let rec inner acc cur ex =
      if ex == -1 then acc
      else
        let o = pow 8 ex in
        let d = cur / o in
        inner ((List.hd @@ digits_of_int d) :: acc) (cur - (d * o)) (ex - 1)
    in
    List.rev @@ inner [] num max_pow

let apply_command state cmd =
  let state = if 0 == List.length state then [ Zero ] else state in
  let new_state =
    match cmd with
    | Digit digit -> state @ [ digit ]
    | Mult digit -> digits_of_int (int_of_digits state * int_of_digits [ digit ])
    | Div digit -> digits_of_int (int_of_digits state / int_of_digits [ digit ])
    | Conv { src : digit; dst : digit } ->
        List.map (fun d -> if d == src then dst else d) state
    | Oct -> int_to_oct_digits (int_of_digits state)
    | Bksp ->
        let rec inner acc = function
          | [] | [ _ ] -> acc
          | x :: rem -> (inner [@tailcall]) (x :: acc) rem
        in
        List.rev @@ inner [] state
  in
  match new_state with
  | [] -> [ Zero ]
  | x :: rem when x == Zero -> rem
  | x :: rem -> x :: rem

let parse input =
  String.concat " " input |> String.split_on_char ' ' |> List.map op_of_string

let part1 buttons =
  let uniq = Hashtbl.create 0 in
  let rec inner height state =
    if height == 0 then int_of_digits state
    else
      let apply cmd =
        let new_state = apply_command state cmd in
        Hashtbl.replace uniq (int_of_digits new_state) ();
        new_state
      in
      let nxt_layer = inner (height - 1) in
      let new_states = List.map apply buttons in
      lst_sum (new_states |> List.map nxt_layer)
  in
  let _ = inner 3 [ Zero ] in
  lst_sum (Hashtbl.to_seq_keys uniq |> List.of_seq) |> Option.some

let part2 input =
  let uniq = Hashtbl.create 0 in
  let rec inner state =
    if Hashtbl.mem uniq state || List.length state > 4 then ()
    else
      let apply = apply_command state in
      let new_states = List.map apply input in
      Hashtbl.replace uniq state ();
      new_states |> List.map inner |> List.hd
  in
  let _ = inner [ Zero ] in
  lst_sum (Hashtbl.to_seq_keys uniq |> Seq.map int_of_digits |> List.of_seq)
  |> Option.some

let test_data = [ "[9] [*9] [/2] [1->9] [oct] [bksp]" ]

let%test _ =
  parse [ "[3]"; "[3]" ]
  |> List.fold_left apply_command [ Zero ]
  = [ Three; Three ]

let%test _ = parse [ "[*3]" ] |> List.fold_left apply_command [ Zero ] = []

let%test _ =
  parse [ "[*3]" ] |> List.fold_left apply_command [ Nine ] = [ Two; Seven ]

let%test _ =
  parse [ "[/7]" ]
  |> List.fold_left apply_command [ One; One; Eight ]
  = [ One; Six ]

let%test _ =
  parse [ "[/7]" ] |> List.fold_left apply_command [ One; Six ] = [ Two ]

let%test _ =
  parse [ "[1->8]" ]
  |> List.fold_left apply_command [ One; Zero; One ]
  = [ Eight; Zero; Eight ]

let%test _ =
  parse [ "[0->8]" ] |> List.fold_left apply_command [ Zero ] = [ Eight ]

let%test _ =
  parse [ "[oct]" ]
  |> List.fold_left apply_command [ One; Two; Three ]
  = [ One; Seven; Three ]

let%test _ =
  parse [ "[oct]"; "[oct]" ]
  |> List.fold_left apply_command [ One; Two; Three ]
  = [ Two; Five; Five ]

let%test _ =
  parse [ "[bksp]" ]
  |> List.fold_left apply_command [ One; Two; Three ]
  = [ One; Two ]

let%test _ =
  parse [ "[bksp]" ] |> List.fold_left apply_command [ Zero ] = [ Zero ]

let%test _ = part1 @@ parse test_data = Some 4268
let%test _ = part2 @@ parse test_data = Some 35332647

let run input_location =
  let input = read_lines input_location |> parse in
  printf "Day 5\n";
  (match part1 input with
  | Some ans -> printf "Part 1: %d\n" ans
  | None -> print_endline "Part 1 is None");
  match part2 input with
  | Some ans -> printf "Part 2: %d\n" ans
  | None -> print_endline "Part 2 is None"
