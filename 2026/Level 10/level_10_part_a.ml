let read_regions filename =
  let channel = open_in filename in
  let regions = ref [] in
  let current = ref [] in
  let flush () =
    if !current <> [] then begin
      regions := List.rev !current :: !regions;
      current := []
    end
  in
  let rec read () =
    match input_line channel with
    | line ->
        let line = String.trim line in
        if line = "" then flush () else current := line :: !current;
        read ()
    | exception End_of_file -> ()
  in
  read ();
  flush ();
  close_in channel;
  List.rev !regions

let distances grid start_row start_col =
  let height = Array.length grid in
  let width = String.length grid.(0) in
  let dist = Array.make_matrix height width (-1) in
  let queue = Queue.create () in
  dist.(start_row).(start_col) <- 0;
  Queue.add (start_row, start_col) queue;
  let steps = [| (-1, 0); (1, 0); (0, -1); (0, 1) |] in
  while not (Queue.is_empty queue) do
    let row, col = Queue.pop queue in
    Array.iter
      (fun (drow, dcol) ->
        let next_row = row + drow in
        let next_col = col + dcol in
        if
          next_row >= 0 && next_row < height && next_col >= 0
          && next_col < width && dist.(next_row).(next_col) < 0
        then
          match grid.(next_row).[next_col] with
          | '.' | '@' | 'S' ->
              dist.(next_row).(next_col) <- dist.(row).(col) + 1;
              Queue.add (next_row, next_col) queue
          | _ -> ())
      steps
  done;
  dist

let minimum_instructions grid =
  let height = Array.length grid in
  let width = String.length grid.(0) in
  let robots = ref [] in
  let shelters = ref [] in
  for row = 0 to height - 1 do
    for col = 0 to width - 1 do
      match grid.(row).[col] with
      | '@' -> robots := (row, col) :: !robots
      | 'S' -> shelters := (row, col) :: !shelters
      | _ -> ()
    done
  done;
  let robots = Array.of_list (List.rev !robots) in
  let shelters = Array.of_list (List.rev !shelters) in
  let count = Array.length robots in
  if Array.length shelters <> count then
    failwith "region has a different number of robots and shelters";
  let infinity = 1_000_000_000 in
  let cost = Array.make_matrix count count infinity in
  for robot = 0 to count - 1 do
    let start_row, start_col = robots.(robot) in
    let dist = distances grid start_row start_col in
    for shelter = 0 to count - 1 do
      let row, col = shelters.(shelter) in
      if dist.(row).(col) >= 0 then cost.(robot).(shelter) <- dist.(row).(col)
    done
  done;

  let states = 1 lsl count in
  let dp = Array.make states infinity in
  dp.(0) <- 0;
  for mask = 0 to states - 1 do
    if dp.(mask) < infinity then begin
      let assigned = ref 0 in
      for bit = 0 to count - 1 do
        if mask land (1 lsl bit) <> 0 then incr assigned
      done;
      if !assigned < count then
        for shelter = 0 to count - 1 do
          if mask land (1 lsl shelter) = 0 then begin
            let next_mask = mask lor (1 lsl shelter) in
            let value = dp.(mask) + cost.(!assigned).(shelter) in
            if value < dp.(next_mask) then dp.(next_mask) <- value
          end
        done
    end
  done;
  dp.(states - 1)

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let regions = read_regions filename in
  let product =
    List.fold_left
      (fun product region ->
        let grid = Array.of_list region in
        let value = minimum_instructions grid in
        Printf.printf "Region: %d\n" value;
        product * value)
      1 regions
  in
  Printf.printf "Product: %d\n" product
