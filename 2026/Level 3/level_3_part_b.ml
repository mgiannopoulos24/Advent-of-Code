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

  let is_tree = Array.make (height * width) false in
  let trees = ref [] in
  Array.iteri
    (fun row line ->
      String.iteri
        (fun col cell ->
          if cell = '#' then begin
            is_tree.((row * width) + col) <- true;
            trees := (row, col) :: !trees
          end)
        line)
    grid;
  let trees = Array.of_list !trees in

  let squares = ref 0 in
  for i = 0 to Array.length trees - 2 do
    let row_a, col_a = trees.(i) in
    for j = i + 1 to Array.length trees - 1 do
      let row_c, col_c = trees.(j) in

      (* Treat the pair as a diagonal. The other corners are integral only
         when the diagonal's row and column deltas have the same parity. *)
      let dr = row_c - row_a in
      let dc = col_c - col_a in
      if (dr + dc) mod 2 = 0 then begin
        let row_b = row_a + ((dr - dc) / 2) in
        let col_b = col_a + ((dr + dc) / 2) in
        let row_d = row_a + ((dr + dc) / 2) in
        let col_d = col_a + ((dc - dr) / 2) in
        let in_bounds row col =
          row >= 0 && row < height && col >= 0 && col < width
        in
        if
          in_bounds row_b col_b
          && in_bounds row_d col_d
          && is_tree.((row_b * width) + col_b)
          && is_tree.((row_d * width) + col_d)
        then incr squares
      end
    done
  done;

  Printf.printf "Squares: %d\n" (!squares / 2)
