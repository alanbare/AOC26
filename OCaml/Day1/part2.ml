let lines = In_channel.with_open_text "input.txt" In_channel.input_lines

(* Turn a sorted list like [1;1;3;3;3;7] into [(1,2); (3,3); (7,1)] *)
(* The nested recursive function does the work, and the list is build from the back *)
(*
    # count_runs [1; 1; 3; 3; 3; 7];;
    count_runs <-- [1; 1; 3; 3; 3; 7]
    count_runs <-- [1; 3; 3; 3; 7]
    count_runs <-- [3; 3; 3; 7]
    count_runs <-- [3; 3; 7]
    count_runs <-- [3; 7]
    count_runs <-- [7]
    count_runs <-- []
    count_runs --> []
    count_runs --> [(7, 1)]
    count_runs --> [(3, 1); (7, 1)]
    count_runs --> [(3, 2); (7, 1)]
    count_runs --> [(3, 3); (7, 1)]
    count_runs --> [(1, 1); (3, 3); (7, 1)]
    count_runs --> [(1, 2); (3, 3); (7, 1)]
    - : (int * int) list = [(1, 2); (3, 3); (7, 1)]
*)
let rec count_runs (list : int list) =
  match list with
  | [] -> []
  | x :: rest -> (
      match count_runs rest with
      | (y, c) :: tail when y = x -> (x, c + 1) :: tail
      | counted -> (x, 1) :: counted)

let rec product_of_top_n n list =
  match (n, list) with
  | 0, _ -> 1
  | _, [] -> 1
  | n, (x, _) :: rest -> x * product_of_top_n (n - 1) rest
(*at any given point multiply current number with the result of the rest of the function*)

let () =
  let numbers = List.map int_of_string lines in
  let sorted_numbers = List.sort compare numbers in
  let pairs = count_runs sorted_numbers in
  let by_count = List.sort (fun (_, c1) (_, c2) -> compare c1 c2) pairs in
  (*sorted list other way around*)
  let top3 = product_of_top_n 3 by_count in
  Printf.printf "Product of top 3: %d\n" top3
