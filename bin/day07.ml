open Base

let build_equations lines =
    let parse_equation (line:string) : (int * int list) option =
        let line = String.to_list line in

        let open Option in
        let ( >>= ) = fun a f -> Option.bind a ~f:f in
        Advent.parse_number line >>= fun (res, line) ->
        Advent.parse_literal ": " line >>= fun (_, line) ->
        let str = String.of_char_list line in
        let str_num_list = String.split str ~on:' ' in
        let ints = List.map str_num_list ~f:Int.of_string_opt |> Advent.unwrap in
        Some(res, ints)
        (* (res, Advent.unwrap int_opts) *)
    in List.map lines ~f:parse_equation |> Advent.unwrap

let pt1_solution equations =
    let calibrate (eq: (int * int list)) =
        let res, lst = eq in
        let rec loop acc lst =
            match lst with
            | [] -> if acc = res then true else false
            | v0 :: lst -> 
                if loop (v0 + acc) lst then true
                else if loop ((Int.max 1 v0) * acc) lst then true
                else false
        in loop 0 lst
    in List.fold_left equations ~init:0 
        ~f:(fun acc (cnt,lst) -> if calibrate (cnt,lst) then acc + cnt else acc)

let concatenation i1 i2 =
    let pow = i2 |> Int.to_float |> Float.log10 |> Float.to_int |> (+) 1 in
    i1 * Int.pow 10 pow + i2
let ( || ) = concatenation

let pt2_solution equations = 
    let calibrate (eq: (int * int list)) =
        let res, lst = eq in
        let rec loop acc lst =
            match lst with
            | [] -> if acc = res then true else false
            | v0 :: lst ->
                    if loop (acc + v0) lst then true
                    else if loop (acc * (Int.max 1 v0)) lst then true
                    else if loop (acc || v0) lst then true
                    else false
        in loop 0 lst
    in List.fold_left equations ~init:0 
        ~f:(fun acc (cnt,lst) -> if calibrate (cnt,lst) then acc + cnt else acc)


let solve () =
    (* let filename = "input/day07_test.txt" in *)
    let filename = "input/day07.txt" in
    let lines = Advent.read_lines filename in
    let equations = build_equations lines in

    let sol = pt1_solution equations in
    Stdio.printf "The sum of the valid test values is %d\n" sol;

    let sol = pt2_solution equations in
    Stdio.printf "The sum of the valid test values with concatenation is %d\n" sol;
    ()

