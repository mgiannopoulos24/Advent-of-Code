let read_parameters filename =
  let channel = open_in filename in
  let seed = ref "" in
  let password_start = ref 0 in
  let password_length = ref 0 in
  let rec loop () =
    match input_line channel with
    | line ->
        let line = String.trim line in
        if line <> "" then begin
          match String.split_on_char ':' line with
          | [ key; value ] ->
              let key = String.trim key in
              let value = String.trim value in
              if key = "Seed" then seed := value
              else if key = "Password start" then
                password_start := int_of_string value
              else if key = "Password length" then
                password_length := int_of_string value
          | _ -> failwith ("bad line: " ^ line)
        end;
        loop ()
    | exception End_of_file -> ()
  in
  loop ();
  close_in channel;
  (!seed, !password_start, !password_length)

(* Length of the string after step k (step 0 is the seed). *)
let length_after seed_length step = seed_length + (step * (step + 1) / 2)

(* Smallest step whose string is long enough to contain position p. *)
let find_step seed_length position =
  let rec upper_bound high =
    if length_after seed_length high > position then high
    else upper_bound (high * 2)
  in
  let high = upper_bound 1 in
  let rec search low high =
    if low >= high then low
    else
      let middle = low + ((high - low) / 2) in
      if length_after seed_length middle > position then search low middle
      else search (middle + 1) high
  in
  search 0 high

let rec character_at seed position =
  let seed_length = String.length seed in
  if position < seed_length then seed.[position]
  else begin
    let step = find_step seed_length position in
    let previous_length = length_after seed_length (step - 1) in
    let offset_in_block = position - previous_length in
    (* Step [step] copied and reversed positions [step-1, 2*step-2]. *)
    let source = (2 * step) - 2 - offset_in_block in
    character_at seed source
  end

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let seed, password_start, password_length = read_parameters filename in
  let password_start = password_start + 100_000_000_000_000 in

  let password =
    String.init password_length (fun index ->
        character_at seed (password_start - 1 + index))
  in
  Printf.printf "Password start: %d\n" password_start;
  Printf.printf "Password: %s\n" password
