type button =
  | Digit of int
  | Mul of int
  | Div of int
  | Replace of int * int
  | Oct
  | Backspace

let max_display = 9999

let int_of_digits digits =
  String.fold_left
    (fun value char -> (value * 10) + (Char.code char - Char.code '0'))
    0 digits

let parse_button token =
  let body = String.sub token 1 (String.length token - 2) in
  if body = "oct" then Oct
  else if body = "bksp" then Backspace
  else if body.[0] = '*' then Mul (int_of_string (String.sub body 1 (String.length body - 1)))
  else if body.[0] = '/' then Div (int_of_string (String.sub body 1 (String.length body - 1)))
  else
    match String.index_opt body '-' with
    | Some arrow ->
        let left = int_of_string (String.sub body 0 arrow) in
        let right = int_of_string (String.sub body (arrow + 2) (String.length body - arrow - 2)) in
        Replace (left, right)
    | None -> Digit (int_of_string body)

let raw_result button value =
  match button with
  | Digit digit -> if value = 0 then digit else (value * 10) + digit
  | Mul factor -> value * factor
  | Div divisor -> value / divisor
  | Replace (from, into) ->
      let digits = string_of_int value in
      let replaced =
        String.map
          (fun char ->
            if Char.code char - Char.code '0' = from then
              Char.chr (Char.code '0' + into)
            else char)
          digits
      in
      int_of_digits replaced
  | Oct -> int_of_digits (Printf.sprintf "%o" value)
  | Backspace -> value / 10

let apply button value =
  let result = raw_result button value in
  if result > max_display then value else result

let read_buttons filename =
  let channel = open_in filename in
  let line = input_line channel in
  close_in channel;
  String.split_on_char ' ' (String.trim line)
  |> List.filter (fun token -> token <> "")
  |> List.map parse_button

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let buttons = read_buttons filename in

  let reached = Array.make (max_display + 1) false in
  reached.(0) <- true;
  let stack = ref [ 0 ] in
  while !stack <> [] do
    let value = List.hd !stack in
    stack := List.tl !stack;
    List.iter
      (fun button ->
        let result = apply button value in
        if not reached.(result) then begin
          reached.(result) <- true;
          stack := result :: !stack
        end)
      buttons
  done;

  let total = ref 0 in
  let count = ref 0 in
  Array.iteri
    (fun value is_reached ->
      if is_reached then begin
        incr count;
        total := !total + value
      end)
    reached;

  Printf.printf "Reachable values: %d\n" !count;
  Printf.printf "Sum: %d\n" !total
