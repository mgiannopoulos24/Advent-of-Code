type equation =
  | At of string * int * int
  | Offset of string * int * int * string
  | Between of string * string * string

let parse_int text =
  if String.length text > 0 && text.[0] = '+' then
    int_of_string (String.sub text 1 (String.length text - 1))
  else int_of_string text

let parse_pair text =
  match String.split_on_char ',' text with
  | [ x; y ] -> (parse_int x, parse_int y)
  | _ -> failwith ("bad coordinates: " ^ text)

let read_equations filename =
  let equations = ref [] in
  let names = Hashtbl.create 1024 in
  let add_name name =
    if not (Hashtbl.mem names name) then
      Hashtbl.add names name (Hashtbl.length names)
  in
  let channel = open_in filename in
  let rec read () =
    match input_line channel with
    | line ->
        let line = String.trim line in
        if line <> "" then begin
          match String.split_on_char ' ' line with
          | [ name; "is"; "at"; coords ] ->
              let x, y = parse_pair coords in
              add_name name;
              equations := At (name, x, y) :: !equations
          | [ name; "is"; delta; "from"; source ] ->
              let dx, dy = parse_pair delta in
              add_name name;
              add_name source;
              equations := Offset (name, dx, dy, source) :: !equations
          | [ name; "is"; "between"; left; "and"; right ] ->
              add_name name;
              add_name left;
              add_name right;
              equations := Between (name, left, right) :: !equations
          | _ -> failwith ("unrecognized line: " ^ line)
        end;
        read ()
    | exception End_of_file -> ()
  in
  read ();
  close_in channel;
  (List.rev !equations, names)

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let equations, names = read_equations filename in
  let variable_count = Hashtbl.length names in
  let equation_count = List.length equations in

  (* Two right-hand sides: one for x, one for y. *)
  let matrix = Array.make_matrix equation_count (variable_count + 2) 0.0 in
  List.iteri
    (fun row equation ->
      let column name = Hashtbl.find names name in
      match equation with
      | At (name, x, y) ->
          matrix.(row).(column name) <- 1.0;
          matrix.(row).(variable_count) <- float_of_int x;
          matrix.(row).(variable_count + 1) <- float_of_int y
      | Offset (name, dx, dy, source) ->
          matrix.(row).(column name) <- 1.0;
          matrix.(row).(column source) <- -1.0;
          matrix.(row).(variable_count) <- float_of_int dx;
          matrix.(row).(variable_count + 1) <- float_of_int dy
      | Between (name, left, right) ->
          matrix.(row).(column name) <- 2.0;
          matrix.(row).(column left) <- -1.0;
          matrix.(row).(column right) <- -1.0)
    equations;

  (* Forward elimination with partial pivoting. *)
  let pivot_column = Array.make equation_count (-1) in
  let pivot_count = ref 0 in
  for column = 0 to variable_count - 1 do
    if !pivot_count < equation_count then begin
      let best = ref !pivot_count in
      for row = !pivot_count + 1 to equation_count - 1 do
        if abs_float matrix.(row).(column) > abs_float matrix.(!best).(column)
        then best := row
      done;
      if abs_float matrix.(!best).(column) > 1e-9 then begin
        let pivot_row = !best in
        if pivot_row <> !pivot_count then begin
          let temporary = matrix.(!pivot_count) in
          matrix.(!pivot_count) <- matrix.(pivot_row);
          matrix.(pivot_row) <- temporary
        end;
        pivot_column.(!pivot_count) <- column;
        let pivot_value = matrix.(!pivot_count).(column) in
        for row = !pivot_count + 1 to equation_count - 1 do
          let factor = matrix.(row).(column) /. pivot_value in
          if factor <> 0.0 then begin
            matrix.(row).(column) <- 0.0;
            for col = column + 1 to variable_count + 1 do
              matrix.(row).(col) <-
                matrix.(row).(col) -. (factor *. matrix.(!pivot_count).(col))
            done
          end
        done;
        incr pivot_count
      end
    end
  done;

  (* Back-substitute; every non-pivot variable is zero. *)
  let x_value = Array.make variable_count 0.0 in
  let y_value = Array.make variable_count 0.0 in
  for row = !pivot_count - 1 downto 0 do
    let column = pivot_column.(row) in
    let sum_x = ref matrix.(row).(variable_count) in
    let sum_y = ref matrix.(row).(variable_count + 1) in
    for col = column + 1 to variable_count - 1 do
      sum_x := !sum_x -. (matrix.(row).(col) *. x_value.(col));
      sum_y := !sum_y -. (matrix.(row).(col) *. y_value.(col))
    done;
    let pivot = matrix.(row).(column) in
    x_value.(column) <- !sum_x /. pivot;
    y_value.(column) <- !sum_y /. pivot
  done;

  let x_index = Hashtbl.find names "X" in
  Printf.printf "X is at %.0f,%.0f\n" x_value.(x_index) y_value.(x_index)
