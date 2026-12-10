let read_barcode filename =
  let channel = open_in filename in
  let buffer = Buffer.create 4096 in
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

let min_instructions barcode =
  let length = String.length barcode in
  let rec try_period period =
    if period > length then length
    else begin
      let valid = ref true in
      let index = ref 0 in
      while !valid && !index <= length - 1 - period do
        let left = barcode.[!index] in
        let right = barcode.[!index + period] in
        if left <> '?' && right <> '?' && left <> right then valid := false;
        incr index
      done;
      if !valid then period else try_period (period + 1)
    end
  in
  try_period 1

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let barcode = read_barcode filename in
  Printf.printf "Barcode length: %d\n" (String.length barcode);
  Printf.printf "Minimum instructions: %d\n" (min_instructions barcode)
