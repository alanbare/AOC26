let read_grid filename =
  In_channel.with_open_text filename In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter (fun s -> s <> "")
  |> List.map (fun line -> Array.init (String.length line) (String.get line))
  |> Array.of_list

let is_square_rotated grid row col =
  let max_row = Array.length grid in
  let max_col = Array.length grid.(row) in
  (* True if (r, c) is inside the grid and is a '#' *)
  let is_hash (r, c) =
    r >= 0 && r < max_row && c >= 0 && c < max_col && grid.(r).(c) = '#'
  in
  let count = ref 0 in
  (* Edge A->B goes down del_row, right del_col *)
  (* del_col starts at 1 so each square is only counted once *)
  for del_row = 0 to max_row do
    for del_col = 1 to max_col do
      let a = (row, col) in
      (* top corner *)
      let b = (row + del_row, col + del_col) in
      (* A + edge *)
      let d = (row + del_col, col - del_row) in
      (* A + edge rotated 90° *)
      let c = (row + del_row + del_col, col + del_col - del_row) in
      (* A + both edges *)
      if is_hash a && is_hash b && is_hash c && is_hash d then incr count
    done
  done;
  !count

let () =
  let grid = read_grid "input.txt" in
  let count = ref 0 in
  for row = 0 to Array.length grid - 1 do
    for col = 0 to Array.length grid.(row) - 1 do
      count := !count + is_square_rotated grid row col
    done
  done;
  Printf.printf "%d\n" !count
