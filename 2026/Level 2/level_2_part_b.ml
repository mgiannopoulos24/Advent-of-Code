let color_index = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | c -> failwith (Printf.sprintf "unknown color: %c" c)

(* Distance from the current waypoint to the very next waypoint of the
   target color. The same color is always six steps ahead. *)
let step_to current target =
  match (target - current + 6) mod 6 with 0 -> 6 | distance -> distance

let read_program filename =
  let channel = open_in filename in
  let buffer = Buffer.create 1024 in
  let rec loop () =
    match input_line channel with
    | line ->
        Buffer.add_string buffer (String.trim line);
        loop ()
    | exception End_of_file -> ()
  in
  loop ();
  close_in channel;
  Buffer.contents buffer

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let program = read_program filename in

  (* Remaining copies of each color. *)
  let counts = Array.make 6 0 in
  String.iter
    (fun color ->
      let index = color_index color in
      counts.(index) <- counts.(index) + 1)
    program;

  let current = ref 0 in
  let total = ref 0 in
  for _ = 1 to String.length program do
    (* Pick the remaining color with the longest next hop. *)
    let best_color = ref (-1) in
    let best_distance = ref (-1) in
    for color = 0 to 5 do
      if counts.(color) > 0 then begin
        let distance = step_to !current color in
        if distance > !best_distance then begin
          best_color := color;
          best_distance := distance
        end
      end
    done;

    counts.(!best_color) <- counts.(!best_color) - 1;
    current := !best_color;
    total := !total + !best_distance
  done;

  Printf.printf "Total distance: %d\n" !total
