
let input = In_channel.with_open_text "input.txt" In_channel.input_all
let char_to_int c =
  (
  match c with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> 0 )

let rec transform_chars_to_ints chars =
  match chars with
  | [] -> [] 
  | x :: rest -> char_to_int x :: transform_chars_to_ints rest

(*position + x = new_postion mod 6
  x = (new_postion - position) mod 6
  but in ocaml mod can be nagative which means go backwards, but we can only go forward in the list
  so forward_dist is x + 6 mod 6
*)
let pmod x = ((x mod 6) + 6) mod 6
let forward_dist old_pos new_pos = pmod (new_pos - old_pos)

(* using intuition that futhest you can move is around the circle and then around the circle - 1, ...
  so just sort the list in reverse order and then traverse it,
  greedy works because we are moving on a circle, if path was different then should use dp.
*)

let rec update_list list =
  match list with
  | [] -> []
  | 0 :: rest -> 6 :: update_list rest
  | x :: rest -> x :: update_list rest

let sort_ints list = List.sort (fun a b -> compare b a) (update_list list)

let rec move_count pos count program =
  match program with
  | [] -> (pos, count)
  | new_pos :: rest ->
    let dist = forward_dist pos new_pos in
    if dist = 0 then
      move_count new_pos (count + 6) rest
    else
      move_count new_pos (count + dist) rest


let () =
  let chars = List.init (String.length input) (String.get input) in
  let program = transform_chars_to_ints chars in
  let program = sort_ints program in
  let (final_pos, total_count) = move_count 0 0 program in
  Printf.printf "Final position: %d\n" final_pos;
  Printf.printf "Total count: %d\n" total_count

