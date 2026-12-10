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

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let seed, password_start, password_length = read_parameters filename in
  let password_end = password_start + password_length - 1 in

  let text = ref seed in
  let step = ref 1 in
  while String.length !text < password_end do
    let size = !step in
    let start = size - 1 in
    let copied = String.sub !text start size in
    let reversed = String.init size (fun index -> copied.[size - 1 - index]) in
    text := !text ^ reversed;
    incr step
  done;

  let password = String.sub !text (password_start - 1) password_length in
  Printf.printf "Steps: %d\n" (!step - 1);
  Printf.printf "Password: %s\n" password
