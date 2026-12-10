let shape_connections = [| 5; 10; 6; 12; 3; 9 |]
let base_times = [| 2; 3; 5; 7; 11; 13 |]
let shape_count = 6
let all_shapes = (1 lsl shape_count) - 1
let directions = [| (1, -1, 0, 4); (2, 0, 1, 8); (4, 1, 0, 1); (8, 0, -1, 2) |]

let shape_index = function
  | '|' -> 0
  | '-' -> 1
  | 'F' -> 2
  | '7' -> 3
  | 'L' -> 4
  | 'J' -> 5
  | c -> failwith (Printf.sprintf "unknown tile: %c" c)

let popcount value =
  let rec loop value count =
    if value = 0 then count else loop (value land (value - 1)) (count + 1)
  in
  loop value 0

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

  let in_bounds row col =
    row >= 0 && row < height && col >= 0 && col < width
  in

  let candidates = Array.make cell_count 0 in
  for row = 0 to height - 1 do
    for col = 0 to width - 1 do
      let cell = (row * width) + col in
      let tile = grid.(row).[col] in
      if tile = '#' then candidates.(cell) <- 0
      else if tile = '.' then begin
        let mask = ref 0 in
        for shape = 0 to shape_count - 1 do
          let connections = shape_connections.(shape) in
          let valid = ref true in
          for direction = 0 to 3 do
            let bit, drow, dcol, _ = directions.(direction) in
            if connections land bit <> 0 then begin
              let neighbor_row = row + drow in
              let neighbor_col = col + dcol in
              if
                (not (in_bounds neighbor_row neighbor_col))
                || grid.(neighbor_row).[neighbor_col] = '#'
              then valid := false
            end
          done;
          if !valid then mask := !mask lor (1 lsl shape)
        done;
        candidates.(cell) <- !mask
      end
      else candidates.(cell) <- 1 lsl shape_index tile
    done
  done;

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
          if not (in_bounds neighbor_row neighbor_col) then begin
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

  let propagate () =
    let queue = Queue.create () in
    let queued = Array.make cell_count false in
    let enqueue cell =
      if candidates.(cell) <> 0 && not queued.(cell) then begin
        queued.(cell) <- true;
        Queue.add cell queue
      end
    in
    for cell = 0 to cell_count - 1 do
      enqueue cell
    done;
    let consistent = ref true in
    while !consistent && not (Queue.is_empty queue) do
      let cell = Queue.pop queue in
      queued.(cell) <- false;
      let updated = candidates.(cell) land allowed_shapes cell in
      if updated = 0 then consistent := false
      else if updated <> candidates.(cell) then begin
        candidates.(cell) <- updated;
        let row = cell / width in
        let col = cell mod width in
        Array.iter
          (fun (_, drow, dcol, _) ->
            let neighbor_row = row + drow in
            let neighbor_col = col + dcol in
            if in_bounds neighbor_row neighbor_col then
              enqueue ((neighbor_row * width) + neighbor_col))
          directions
      end
    done;
    !consistent
  in

  let forbidden direction cell =
    let new_mask = ref 0 in
    let mask = candidates.(cell) in
    for shape = 0 to shape_count - 1 do
      if mask land (1 lsl shape) <> 0 then
        if shape_connections.(shape) land direction = 0 then
          new_mask := !new_mask lor (1 lsl shape)
    done;
    let changed = !new_mask <> mask in
    candidates.(cell) <- !new_mask;
    changed
  in

  let total_cells =
    Array.fold_left (fun count mask -> if mask <> 0 then count + 1 else count) 0
      candidates
  in

  if not (propagate ()) then failwith "contradiction in initial propagation";

  let solved = ref false in
  while not !solved do
    (* Directions that every remaining shape of a cell uses. *)
    let forced = Array.make cell_count 0 in
    for cell = 0 to cell_count - 1 do
      let mask = candidates.(cell) in
      if mask <> 0 then begin
        let common = ref 0b1111 in
        for shape = 0 to shape_count - 1 do
          if mask land (1 lsl shape) <> 0 then
            common := !common land shape_connections.(shape)
        done;
        forced.(cell) <- !common
      end
    done;

    (* Components of forced edges. *)
    let parent = Array.init cell_count (fun cell -> cell) in
    let rec find cell =
      if parent.(cell) = cell then cell
      else begin
        let root = find parent.(cell) in
        parent.(cell) <- root;
        root
      end
    in
    let union left right =
      let root_left = find left in
      let root_right = find right in
      if root_left <> root_right then parent.(root_left) <- root_right
    in

    for cell = 0 to cell_count - 1 do
      if candidates.(cell) <> 0 then begin
        let row = cell / width in
        let col = cell mod width in
        for direction = 0 to 3 do
          let bit, drow, dcol, _ = directions.(direction) in
          if forced.(cell) land bit <> 0 then
            union cell ((row + drow) * width + (col + dcol))
        done
      end
    done;

    let component_size = Array.make cell_count 0 in
    let component_edges = Array.make cell_count 0 in
    let component_all_degree_two = Array.make cell_count true in
    for cell = 0 to cell_count - 1 do
      if candidates.(cell) <> 0 then begin
        let root = find cell in
        component_size.(root) <- component_size.(root) + 1;
        if popcount forced.(cell) <> 2 then
          component_all_degree_two.(root) <- false;
        let row = cell / width in
        let col = cell mod width in
        for direction = 0 to 3 do
          let bit, drow, dcol, _ = directions.(direction) in
          if forced.(cell) land bit <> 0 then begin
            let neighbor = (row + drow) * width + (col + dcol) in
            if neighbor > cell then
              component_edges.(root) <- component_edges.(root) + 1
          end
        done
      end
    done;

    let premature_cycle = ref false in
    for cell = 0 to cell_count - 1 do
      if
        component_size.(cell) > 1
        && find cell = cell
        && component_all_degree_two.(cell)
        && component_edges.(cell) = component_size.(cell)
      then
        if component_size.(cell) = total_cells then solved := true
        else premature_cycle := true
    done;

    if !premature_cycle then failwith "premature cycle";
    if not !solved then begin
      (* A forced path may not connect its own two endpoints. *)
      let progress = ref false in
      for cell = 0 to cell_count - 1 do
        if candidates.(cell) <> 0 && popcount forced.(cell) < 2 then begin
          let row = cell / width in
          let col = cell mod width in
          for direction = 0 to 3 do
            let bit, drow, dcol, opposite = directions.(direction) in
            let neighbor_row = row + drow in
            let neighbor_col = col + dcol in
            if in_bounds neighbor_row neighbor_col then begin
              let neighbor = (neighbor_row * width) + neighbor_col in
              if
                neighbor > cell
                && candidates.(neighbor) <> 0
                && popcount forced.(neighbor) < 2
                && find neighbor = find cell
              then begin
                let changed_left = forbidden bit cell in
                let changed_right = forbidden opposite neighbor in
                if changed_left || changed_right then progress := true
              end
            end
          done
        end
      done;
      if not !progress then failwith "stuck: no forced edges can be ruled out";
      if not (propagate ()) then failwith "contradiction after forbidding edge"
    end
  done;

  let total = ref 0 in
  for cell = 0 to cell_count - 1 do
    let mask = candidates.(cell) in
    if mask <> 0 then begin
      let shape = ref (-1) in
      for candidate = 0 to shape_count - 1 do
        if mask land (1 lsl candidate) <> 0 then shape := candidate
      done;
      let row = cell / width in
      let col = cell mod width in
      total := !total + (base_times.(!shape) * (1 + row + (1000 * col)))
    end
  done;

  Printf.printf "Total print time: %d\n" !total
