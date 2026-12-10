let max_id = 2026

type point = { x : int; y : int }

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

(* The eight symmetries of the square lattice. *)
let transforms point =
  let { x; y } = point in
  [
    { x; y };
    { x; y = -y };
    { x = -x; y };
    { x = -x; y = -y };
    { x = y; y = x };
    { x = y; y = -x };
    { x = -y; y = x };
    { x = -y; y = -x };
  ]

let delta a b = { x = b.x - a.x; y = b.y - a.y }
let add a b = { x = a.x + b.x; y = a.y + b.y }

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let adjacency, present = read_graph filename in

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

  (* Canonical lattice coordinates: corner is (0,0), the adjacent corner
     lies on one axis, and the distances determine the other coordinate. *)
  let coord id =
    let x = (from_corner.(id) + from_adjacent.(id) - middle_distance) / 2 in
    let y = from_corner.(id) - x in
    { x; y }
  in

  let p1 = coord 1 in
  let p2 = coord 2 in
  let p3 = coord 3 in
  let p2026 = coord 2026 in

  (* Required coordinates from the puzzle. *)
  let target1 = { x = 47; y = 30 } in
  let target2 = { x = 29; y = 59 } in
  let target3 = { x = 56; y = 35 } in

  let want2 = delta target1 target2 in
  let want3 = delta target1 target3 in
  let have2 = delta p1 p2 in
  let have3 = delta p1 p3 in
  let transformed2 = transforms have2 in
  let transformed3 = transforms have3 in

  let rec find_index index =
    if index >= 8 then failwith "no matching orientation"
    else if
      List.nth transformed2 index = want2
      && List.nth transformed3 index = want3
    then index
    else find_index (index + 1)
  in

  let index = find_index 0 in
  let offset = List.nth (transforms (delta p1 p2026)) index in
  let answer = add target1 offset in

  Printf.printf "Light 2026 coordinates: %d,%d\n" answer.x answer.y
