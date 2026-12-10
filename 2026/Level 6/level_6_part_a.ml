let max_id = 2026

let split_on_char separator text =
  String.split_on_char separator text |> List.filter (fun part -> part <> "")

let read_graph filename =
  let adjacency = Array.init (max_id + 1) (fun _ -> []) in
  let present = Array.make (max_id + 1) false in
  let add_edge left right =
    adjacency.(left) <- right :: adjacency.(left);
    adjacency.(right) <- left :: adjacency.(right);
    present.(left) <- true;
    present.(right) <- true
  in
  let channel = open_in filename in
  let rec loop () =
    match input_line channel with
    | line ->
        let line = String.trim line in
        if line <> "" then begin
          let dash = String.index line '-' in
          let left = int_of_string (String.sub line 0 dash) in
          let right_text =
            String.sub line (dash + 1) (String.length line - dash - 1)
          in
          List.iter
            (fun right -> add_edge left (int_of_string right))
            (split_on_char ',' right_text)
        end;
        loop ()
    | exception End_of_file -> ()
  in
  loop ();
  close_in channel;
  (adjacency, present)

let bfs adjacency start =
  let distance = Array.make (max_id + 1) (-1) in
  let queue = Queue.create () in
  distance.(start) <- 0;
  Queue.add start queue;
  while not (Queue.is_empty queue) do
    let node = Queue.pop queue in
    List.iter
      (fun neighbor ->
        if distance.(neighbor) = -1 then begin
          distance.(neighbor) <- distance.(node) + 1;
          Queue.add neighbor queue
        end)
      adjacency.(node)
  done;
  distance

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let adjacency, present = read_graph filename in

  (* Start from any corner (degree two) and find the opposite corner. *)
  let corner = ref (-1) in
  for id = 0 to max_id do
    if !corner = -1 && present.(id) && List.length adjacency.(id) = 2 then
      corner := id
  done;
  let corner = !corner in
  let from_corner = bfs adjacency corner in

  let diameter = ref 0 in
  for id = 0 to max_id do
    if present.(id) && from_corner.(id) > !diameter then
      diameter := from_corner.(id)
  done;
  let middle_distance = !diameter / 2 in

  (* Pick one of the two corners adjacent to the starting corner. *)
  let adjacent_corner = ref (-1) in
  for id = 0 to max_id do
    if
      !adjacent_corner = -1
      && id <> corner
      && present.(id)
      && from_corner.(id) = middle_distance
      && List.length adjacency.(id) = 2
    then adjacent_corner := id
  done;
  let adjacent_corner = !adjacent_corner in
  let from_adjacent = bfs adjacency adjacent_corner in

  let center = ref (-1) in
  for id = 0 to max_id do
    if
      present.(id)
      && from_corner.(id) = middle_distance
      && from_adjacent.(id) = middle_distance
    then center := id
  done;

  Printf.printf "Grid size: %dx%d\n" (middle_distance + 1) (middle_distance + 1);
  Printf.printf "Middle light: %d\n" !center
