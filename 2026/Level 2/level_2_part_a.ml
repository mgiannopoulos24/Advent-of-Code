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

  let _, total =
    String.fold_left
      (fun (current, total) color ->
        let target = color_index color in
        (target, total + step_to current target))
      (0, 0) program
  in

  Printf.printf "Total distance: %d\n" total
