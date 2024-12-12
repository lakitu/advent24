(* https://adventofcode.com/2024/day/2 *)
let line_to_report acc line = 
    let string_levels = String.split_on_char ' ' line in
    let levels = List.map int_of_string string_levels in
    match acc with
    | [] -> [levels]
    | _  -> levels :: acc

let is_between value min max = value >= min && value <= max

let is_safe_report report = 
    let for_all_adjacent (f:'a->'a->bool)(lst:'a list) =
        let rec aux lst = 
            match lst with
            | [] -> true
            | [_] -> true
            | v0 :: v1 :: lst -> (f v0 v1) && aux (v1::lst)
        in aux lst in
    let is_increasing_safely = 
        let f = fun v0 v1 -> is_between (v1-v0) 1 3 in
        for_all_adjacent f report in
    let is_decreasing_safely = 
        let f = fun (v0:int) (v1:int) -> is_between(v1-v0)(-3)(-1) in
        for_all_adjacent f report in
    is_increasing_safely || is_decreasing_safely

let is_safe_dampened report = 
    let for_all_adjacent (f:'a->'a->bool)(lst:'a list) =
        let rec aux lst rem dampened = 
            match lst with
            | [] -> true
            | [_] -> true
            | v0 :: v1 :: lst -> (
                let f_is_true = f v0 v1 in
                match (f_is_true, dampened) with
                | true, _ -> aux (v1::lst) (v0::rem) dampened
                | false, false -> 
                        aux (v0::lst) rem true || (* skip v1 and see if works *)
                        aux (List.rev(v1::rem)@lst) [] true (* remove v0 and try again *)
                | false, true -> false
            ) in 
        aux lst [] false in
    let is_increasing_safely = 
        let f = fun v0 v1 -> is_between (v1-v0) 1 3 in
        for_all_adjacent f report in
    let is_decreasing_safely = 
        let f = fun (v0:int) (v1:int) -> is_between(v1-v0)(-3)(-1) in
        for_all_adjacent f report in
    is_increasing_safely || is_decreasing_safely
        
let solve () = 
    let filename = "input/day02.txt" in
    let lines = Advent.read_lines filename in
    (* let lines = ["7 6 4 2 1";"1 2 7 8 9";"9 7 6 2 1"; "1 3 2 4 5";"8 6 4 4 1";"1 3 6 7 9"] in *)
    let reports = List.fold_left line_to_report [] lines in
    let int_of_bool b = match b with true->1 | false->0 in
    let num_safe = List.fold_left (fun acc report ->
        (int_of_bool(is_safe_report report)) + acc) 0 reports in
    let num_safe_when_dampened = List.fold_left (fun acc report ->
        (int_of_bool(is_safe_dampened report)) + acc) 0 reports in
    Printf.printf "Part 1 answer: %d\nPart 2 answer: %d\n" num_safe num_safe_when_dampened

