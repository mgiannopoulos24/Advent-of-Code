let read_grid filename =
  let channel = open_in filename in
  let rec loop acc =
    match input_line channel with
    | line ->
        let line = String.trim line in
        let acc = if line = "" then acc else line :: acc in
        loop acc
    | exception End_of_file -> List.rev acc
  in
  let rows = loop [] in
  close_in channel;
  Array.of_list rows

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let grid = read_grid filename in
  let height = Array.length grid in
  let width = if height = 0 then 0 else String.length grid.(0) in

  let is_tree row col = grid.(row).[col] = '#' in

  let squares = ref 0 in
  for row = 0 to height - 2 do
    for col = 0 to width - 2 do
      if is_tree row col then
        let max_size = min (height - 1 - row) (width - 1 - col) in
        for size = 1 to max_size do
          if
            is_tree row (col + size)
            && is_tree (row + size) col
            && is_tree (row + size) (col + size)
          then incr squares
        done
    done
  done;

  Printf.printf "Squares: %d\n" !squares
