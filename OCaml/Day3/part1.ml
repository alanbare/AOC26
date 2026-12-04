let read_grid filename =
  In_channel.with_open_text filename In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter (fun s -> s <> "")
  |> List.map (fun line -> Array.init (String.length line) (String.get line))
  |> Array.of_list

let is_square grid row col length =
  let max_row = Array.length grid in
  let max_col = Array.length grid.(row) in
  (* Bottom-right corner would be off the grid *)
  if row + length >= max_row || col + length >= max_col then
    false
  else
    (* Check all four corners are '#' *)
    if grid.(row).(col) = '#' &&                    (* top-left *)
      grid.(row).(col + length) = '#' &&            (* top-right *)
      grid.(row + length).(col) = '#' &&            (* bottom-left *)
      grid.(row + length).(col + length) = '#' then (* bottom-right *)
        true
    else
      false

let () =
  let grid = read_grid "input.txt" in
  let count = ref 0 in
  for row = 0 to Array.length grid - 1 do
    for col = 0 to Array.length grid.(row) - 1 do
      for length = 1 to Array.length grid.(row) - col - 1 do
        if is_square grid row col length then incr count
      done
    done
  done;
  Printf.printf "%d\n" !count
