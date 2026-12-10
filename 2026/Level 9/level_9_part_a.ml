let shape_connections = [| 5; 10; 6; 12; 3; 9 |]
let base_times = [| 2; 3; 5; 7; 11; 13 |]
let shape_count = 6
let all_shapes = (1 lsl shape_count) - 1

let shape_mask = function
  | '|' -> 1 lsl 0
  | '-' -> 1 lsl 1
  | 'F' -> 1 lsl 2
  | '7' -> 1 lsl 3
  | 'L' -> 1 lsl 4
  | 'J' -> 1 lsl 5
  | '.' -> all_shapes
  | '#' -> 0
  | c -> failwith (Printf.sprintf "unknown tile: %c" c)

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let channel = open_in filename in
  let rows = ref [] in
  let rec read () =
    match input_line channel with
    | line ->
        let line = String.trim line in
        if line <> "" then rows := line :: !rows;
        read ()
    | exception End_of_file -> ()
  in
  read ();
  close_in channel;
  let grid = Array.of_list (List.rev !rows) in
  let height = Array.length grid in
  let width = if height = 0 then 0 else String.length grid.(0) in
  let cell_count = height * width in

  let candidates = Array.make cell_count 0 in
  for row = 0 to height - 1 do
    for col = 0 to width - 1 do
      candidates.((row * width) + col) <- shape_mask grid.(row).[col]
    done
  done;

  (* bit, drow, dcol, opposite bit *)
  let directions =
    [| (1, -1, 0, 4); (2, 0, 1, 8); (4, 1, 0, 1); (8, 0, -1, 2) |]
  in

  let allowed_shapes cell =
    let mask = candidates.(cell) in
    let row = cell / width in
    let col = cell mod width in
    let allowed = ref 0 in
    for shape = 0 to shape_count - 1 do
      if mask land (1 lsl shape) <> 0 then begin
        let connections = shape_connections.(shape) in
        let valid = ref true in
        for direction = 0 to 3 do
          let bit, drow, dcol, opposite = directions.(direction) in
          let neighbor_row = row + drow in
          let neighbor_col = col + dcol in
          let connects = connections land bit <> 0 in
          if
            neighbor_row < 0 || neighbor_row >= height || neighbor_col < 0
            || neighbor_col >= width
          then begin
            if connects then valid := false
          end
          else begin
            let neighbor_mask =
              candidates.((neighbor_row * width) + neighbor_col)
            in
            if neighbor_mask = 0 then begin
              if connects then valid := false
            end
            else begin
              let has_connect = ref false in
              let has_disconnect = ref false in
              for other = 0 to shape_count - 1 do
                if neighbor_mask land (1 lsl other) <> 0 then
                  if shape_connections.(other) land opposite <> 0 then
                    has_connect := true
                  else has_disconnect := true
              done;
              if connects && not !has_connect then valid := false;
              if (not connects) && not !has_disconnect then valid := false
            end
          end
        done;
        if !valid then allowed := !allowed lor (1 lsl shape)
      end
    done;
    !allowed
  in

  let queue = Queue.create () in
  let queued = Array.make cell_count false in
  let enqueue cell =
    if not queued.(cell) then begin
      queued.(cell) <- true;
      Queue.add cell queue
    end
  in
  for cell = 0 to cell_count - 1 do
    if candidates.(cell) <> 0 then enqueue cell
  done;

  while not (Queue.is_empty queue) do
    let cell = Queue.pop queue in
    queued.(cell) <- false;
    let allowed = allowed_shapes cell in
    let updated = candidates.(cell) land allowed in
    if updated <> candidates.(cell) then begin
      candidates.(cell) <- updated;
      let row = cell / width in
      let col = cell mod width in
      Array.iter
        (fun (_, drow, dcol, _) ->
          let neighbor_row = row + drow in
          let neighbor_col = col + dcol in
          if
            neighbor_row >= 0 && neighbor_row < height && neighbor_col >= 0
            && neighbor_col < width
          then begin
            let neighbor = (neighbor_row * width) + neighbor_col in
            if candidates.(neighbor) <> 0 then enqueue neighbor
          end)
        directions
    end
  done;

  let total = ref 0 in
  for cell = 0 to cell_count - 1 do
    let mask = candidates.(cell) in
    if mask <> 0 && mask land (mask - 1) = 0 then begin
      let shape = int_of_float (log (float_of_int mask) /. log 2.0 +. 0.5) in
      let row = cell / width in
      let col = cell mod width in
      total := !total + (base_times.(shape) * (1 + row + (1000 * col)))
    end
  done;

  Printf.printf "Total print time: %d\n" !total
