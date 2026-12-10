type robot = {
  size : int;
  trans : int array array;
  pred : int array array array;
  goal : int;
}

type pattern = {
  members : int array;
  strides : int array;
  dist : int array;
}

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

let build_robot grid start_row start_col =
  let height = Array.length grid in
  let width = String.length grid.(0) in
  let steps = [| (-1, 0); (1, 0); (0, -1); (0, 1) |] in
  let index = Hashtbl.create 2048 in
  let cells = ref [] in
  let count = ref 0 in
  let queue = Queue.create () in
  let add row col =
    if not (Hashtbl.mem index (row, col)) then begin
      Hashtbl.add index (row, col) !count;
      incr count;
      cells := (row, col) :: !cells;
      Queue.add (row, col) queue
    end
  in
  add start_row start_col;
  while not (Queue.is_empty queue) do
    let row, col = Queue.pop queue in
    Array.iter
      (fun (drow, dcol) ->
        let next_row = row + drow in
        let next_col = col + dcol in
        if
          next_row >= 0 && next_row < height && next_col >= 0
          && next_col < width
        then
          match grid.(next_row).[next_col] with
          | '.' | '@' | 'S' -> add next_row next_col
          | _ -> ())
      steps
  done;
  let order = Array.of_list (List.rev !cells) in
  let size = Array.length order in
  let trans = Array.make_matrix size 4 0 in
  for state = 0 to size - 1 do
    let row, col = order.(state) in
    for direction = 0 to 3 do
      let drow, dcol = steps.(direction) in
      let next_row = row + drow in
      let next_col = col + dcol in
      if
        next_row >= 0 && next_row < height && next_col >= 0
        && next_col < width
      then
        match grid.(next_row).[next_col] with
        | '.' | '@' | 'S' ->
            trans.(state).(direction) <- Hashtbl.find index (next_row, next_col)
        | _ -> trans.(state).(direction) <- state
      else trans.(state).(direction) <- state
    done
  done;

  (* Reverse edges: all cells whose move in a direction lands here. *)
  let pred = Array.make_matrix size 4 [] in
  for state = 0 to size - 1 do
    for direction = 0 to 3 do
      let target = trans.(state).(direction) in
      pred.(target).(direction) <- state :: pred.(target).(direction)
    done
  done;
  let pred = Array.map (Array.map Array.of_list) pred in

  let goals = ref [] in
  for state = 0 to size - 1 do
    let row, col = order.(state) in
    if grid.(row).[col] = 'S' then goals := state :: !goals
  done;
  let goal =
    match !goals with
    | [ goal ] -> goal
    | _ -> failwith "expected exactly one shelter per robot component"
  in
  { size; trans; pred; goal }

(* Exact distance-to-goal database for the product of a group of robots. *)
let build_pattern robots members =
  let count = Array.length members in
  let strides = Array.make count 1 in
  for i = 1 to count - 1 do
    strides.(i) <-
      strides.(i - 1) * robots.(members.(i - 1)).size
  done;
  let total = strides.(count - 1) * robots.(members.(count - 1)).size in
  let dist = Array.make total (-1) in
  let goal_index = ref 0 in
  for i = 0 to count - 1 do
    goal_index :=
      !goal_index + (robots.(members.(i)).goal * strides.(i))
  done;
  dist.(!goal_index) <- 0;
  let queue = Queue.create () in
  Queue.add !goal_index queue;
  let positions = Array.make count 0 in
  let decode state =
    let remaining = ref state in
    for i = 0 to count - 1 do
      positions.(i) <- !remaining mod robots.(members.(i)).size;
      remaining := !remaining / robots.(members.(i)).size
    done
  in
  let rec combinations i base move depth =
    if i = count then begin
      if dist.(base) < 0 then begin
        dist.(base) <- depth;
        Queue.add base queue
      end
    end
    else begin
      let predecessors = robots.(members.(i)).pred.(positions.(i)).(move) in
      Array.iter
        (fun predecessor ->
          let saved = positions.(i) in
          positions.(i) <- predecessor;
          combinations (i + 1) (base + (predecessor * strides.(i))) move depth;
          positions.(i) <- saved)
        predecessors
    end
  in
  while not (Queue.is_empty queue) do
    let state = Queue.pop queue in
    let depth = dist.(state) + 1 in
    decode state;
    for move = 0 to 3 do
      combinations 0 0 move depth
    done
  done;
  { members; strides; dist }

type heap = {
  mutable heap_size : int;
  mutable data : (int * int * int) array;
}

let create_heap () = { heap_size = 0; data = Array.make 1024 (0, 0, 0) }

let heap_push heap item =
  if heap.heap_size = Array.length heap.data then begin
    let bigger = Array.make (2 * Array.length heap.data) (0, 0, 0) in
    Array.blit heap.data 0 bigger 0 heap.heap_size;
    heap.data <- bigger
  end;
  let position = ref heap.heap_size in
  heap.heap_size <- heap.heap_size + 1;
  let continue = ref true in
  while !continue && !position > 0 do
    let parent = (!position - 1) / 2 in
    let parent_f, _, _ = heap.data.(parent) in
    let item_f, _, _ = item in
    if parent_f <= item_f then continue := false
    else begin
      heap.data.(!position) <- heap.data.(parent);
      position := parent
    end
  done;
  heap.data.(!position) <- item

let heap_pop heap =
  let result = heap.data.(0) in
  heap.heap_size <- heap.heap_size - 1;
  if heap.heap_size > 0 then begin
    let last = heap.data.(heap.heap_size) in
    let position = ref 0 in
    let continue = ref true in
    while !continue do
      let left = (2 * !position) + 1 in
      if left >= heap.heap_size then continue := false
      else begin
        let right = left + 1 in
        let child =
          if right < heap.heap_size then begin
            let left_f, _, _ = heap.data.(left) in
            let right_f, _, _ = heap.data.(right) in
            if right_f < left_f then right else left
          end
          else left
        in
        let child_f, _, _ = heap.data.(child) in
        let last_f, _, _ = last in
        if child_f < last_f then begin
          heap.data.(!position) <- heap.data.(child);
          position := child
        end
        else continue := false
      end
    done;
    heap.data.(!position) <- last
  end;
  result

let solve_region grid =
  let height = Array.length grid in
  let width = String.length grid.(0) in
  let robots = ref [] in
  for row = 0 to height - 1 do
    for col = 0 to width - 1 do
      if grid.(row).[col] = '@' then
        robots := build_robot grid row col :: !robots
    done
  done;
  let robots = Array.of_list (List.rev !robots) in
  let robot_count = Array.length robots in

  let max_size =
    Array.fold_left (fun best robot -> max best robot.size) 1 robots
  in
  let bits = ref 1 in
  while 1 lsl !bits < max_size do
    incr bits
  done;
  let bits = !bits in
  let mask = (1 lsl bits) - 1 in

  (* Groups of at most three robots for the pattern databases. *)
  let groups = ref [] in
  let start = ref 0 in
  while !start < robot_count do
    let size = min 3 (robot_count - !start) in
    groups := Array.init size (fun offset -> !start + offset) :: !groups;
    start := !start + size
  done;
  let groups = Array.of_list (List.rev !groups) in
  let patterns =
    Array.map (fun members -> build_pattern robots members) groups
  in

  let dead = max_int / 4 in
  let heuristic state =
    let value = ref 0 in
    let alive = ref true in
    Array.iter
      (fun pattern ->
        if !alive then begin
          let index = ref 0 in
          Array.iteri
            (fun position robot ->
              let cell = (state lsr (bits * robot)) land mask in
              index := !index + (cell * pattern.strides.(position)))
            pattern.members;
          let distance = pattern.dist.(!index) in
          if distance < 0 then alive := false
          else if distance > !value then value := distance
        end)
      patterns;
    if !alive then !value else dead
  in

  if robot_count <= 3 then patterns.(0).dist.(0)
  else begin
    let goal_state = ref 0 in
    for robot = 0 to robot_count - 1 do
      goal_state :=
        !goal_state lor (robots.(robot).goal lsl (bits * robot))
    done;
    let goal_state = !goal_state in

    let best = Hashtbl.create 65536 in
    Hashtbl.add best 0 0;
    let heap = create_heap () in
    heap_push heap (heuristic 0, 0, 0);
    let answer = ref (-1) in
    while !answer < 0 do
      let _, cost, state = heap_pop heap in
      if state = goal_state then answer := cost
      else begin
        let current =
          match Hashtbl.find_opt best state with
          | Some value -> value
          | None -> max_int
        in
        if current = cost then
          for move = 0 to 3 do
            let next = ref 0 in
            for robot = 0 to robot_count - 1 do
              let cell = (state lsr (bits * robot)) land mask in
              let next_cell = robots.(robot).trans.(cell).(move) in
              next := !next lor (next_cell lsl (bits * robot))
            done;
            let next_cost = cost + 1 in
            let known =
              match Hashtbl.find_opt best !next with
              | Some value -> value
              | None -> max_int
            in
            if next_cost < known then begin
              let estimate = heuristic !next in
              if estimate < dead then begin
                Hashtbl.replace best !next next_cost;
                heap_push heap (next_cost + estimate, next_cost, !next)
              end
            end
          done
      end
    done;
    !answer
  end

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let regions = read_regions filename in
  let product =
    List.fold_left
      (fun product region ->
        let grid = Array.of_list region in
        let value = solve_region grid in
        Printf.printf "Region: %d\n" value;
        product * value)
      1 regions
  in
  Printf.printf "Product: %d\n" product
