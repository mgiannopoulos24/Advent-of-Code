let color_index = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | c -> failwith (Printf.sprintf "unknown color: %c" c)

let min_instructions pattern =
  let length = String.length pattern in
  let rec try_period period =
    if period > length then length
    else begin
      let seen = Array.make period (-1) in
      let valid = ref true in
      let index = ref 0 in
      while !valid && !index < length do
        let cell = pattern.[!index] in
        if cell <> '?' then begin
          let color = color_index cell in
          let slot = !index mod period in
          if seen.(slot) = -1 then seen.(slot) <- color
          else if seen.(slot) <> color then valid := false
        end;
        incr index
      done;
      if !valid then period else try_period (period + 1)
    end
  in
  try_period 1

let read_barcodes filename =
  let channel = open_in filename in
  let rec loop acc =
    match input_line channel with
    | line ->
        let line = String.trim line in
        let acc = if line = "" then acc else line :: acc in
        loop acc
    | exception End_of_file -> List.rev acc
  in
  let barcodes = loop [] in
  close_in channel;
  barcodes

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let total =
    read_barcodes filename
    |> List.fold_left
         (fun sum barcode -> sum + min_instructions barcode)
         0
  in
  Printf.printf "Total instructions: %d\n" total
