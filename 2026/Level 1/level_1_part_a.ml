let read_ids filename =
  let channel = open_in filename in
  let rec loop acc =
    match input_line channel with
    | line ->
        let line = String.trim line in
        let acc = if line = "" then acc else int_of_string line :: acc in
        loop acc
    | exception End_of_file -> List.rev acc
  in
  let ids = loop [] in
  close_in channel;
  ids

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in

  (* Count how often each ID appears. *)
  let ids = read_ids filename in
  let counts = Hashtbl.create 1024 in
  List.iter
    (fun id ->
      let previous = Option.value (Hashtbl.find_opt counts id) ~default:0 in
      Hashtbl.replace counts id (previous + 1))
    ids;

  (* Rank by count, highest first; break ties by taking the larger ID. *)
  let ranked =
    Hashtbl.to_seq counts |> List.of_seq
    |> List.sort (fun (id_a, count_a) (id_b, count_b) ->
           match compare count_b count_a with
           | 0 -> compare id_b id_a
           | order -> order)
  in

  let top_three = List.filteri (fun index _ -> index < 3) ranked in
  List.iter
    (fun (id, count) -> Printf.printf "ID %d appears %d times\n" id count)
    top_three;

  let product = List.fold_left (fun acc (id, _) -> acc * id) 1 top_three in
  Printf.printf "Product of the three most common IDs: %d\n" product
