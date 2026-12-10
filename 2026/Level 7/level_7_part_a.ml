let parse_int text =
  if String.length text > 0 && text.[0] = '+' then
    int_of_string (String.sub text 1 (String.length text - 1))
  else int_of_string text

let parse_pair text =
  match String.split_on_char ',' text with
  | [ x; y ] -> (parse_int x, parse_int y)
  | _ -> failwith ("bad coordinates: " ^ text)

let () =
  let filename =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "input.txt"
  in
  let at = ref [] in
  let offsets = ref [] in
  let between = ref [] in

  let channel = open_in filename in
  let rec read () =
    match input_line channel with
    | line ->
        let line = String.trim line in
        if line <> "" then begin
          match String.split_on_char ' ' line with
          | [ name; "is"; "at"; coords ] ->
              let x, y = parse_pair coords in
              at := (name, x, y) :: !at
          | [ name; "is"; delta; "from"; source ] ->
              let dx, dy = parse_pair delta in
              offsets := (name, dx, dy, source) :: !offsets
          | [ name; "is"; "between"; left; "and"; right ] ->
              between := (name, left, right) :: !between
          | _ -> failwith ("unrecognized line: " ^ line)
        end;
        read ()
    | exception End_of_file -> ()
  in
  read ();
  close_in channel;

  let positions = Hashtbl.create 1024 in
  List.iter
    (fun (name, x, y) -> Hashtbl.replace positions name (x, y))
    !at;

  let changed = ref true in
  while !changed do
    changed := false;

    List.iter
      (fun (name, dx, dy, source) ->
        match (Hashtbl.find_opt positions source, Hashtbl.find_opt positions name) with
        | Some (x, y), None ->
            Hashtbl.replace positions name (x + dx, y + dy);
            changed := true
        | None, Some (x, y) ->
            Hashtbl.replace positions source (x - dx, y - dy);
            changed := true
        | _ -> ())
      !offsets;

    List.iter
      (fun (name, left, right) ->
        match
          ( Hashtbl.find_opt positions left,
            Hashtbl.find_opt positions right,
            Hashtbl.find_opt positions name )
        with
        | Some (x1, y1), Some (x2, y2), None ->
            Hashtbl.replace positions name ((x1 + x2) / 2, (y1 + y2) / 2);
            changed := true
        | Some (x, y), None, Some (zx, zy) ->
            Hashtbl.replace positions right ((2 * zx) - x, (2 * zy) - y);
            changed := true
        | None, Some (x, y), Some (zx, zy) ->
            Hashtbl.replace positions left ((2 * zx) - x, (2 * zy) - y);
            changed := true
        | _ -> ())
      !between
  done;

  match Hashtbl.find_opt positions "SHOVEL" with
  | Some (x, y) -> Printf.printf "SHOVEL is at %d,%d\n" x y
  | None -> print_endline "SHOVEL location is still unknown"
