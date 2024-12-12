(* type 'a parser = char list -> ('a * char list) option *)


let parse_number (lst:char list) : (int * char list) option =
    let rec loop acc lst =
        match lst with
        | [] -> Option.map (fun acc -> (acc,[])) acc 
        | ch :: lst ->
            match ch |> int_of_char |> Advent.int_of_ascii with
            | None -> Option.map (fun acc -> acc, ch::lst) acc
            | Some num -> 
                    let acc = Option.value ~default:0 acc in
                    loop (Some(10*acc+num)) lst
    in loop None lst

let parse_literal (literal:string) (lst: char list) : (unit * char list) option =
    let literal_list = literal |> String.to_seq |> List.of_seq in
    let rec loop ll cl =
        match ll, cl with
        | [], _ -> Some ((), cl)
        | c :: cs, x :: xs ->
                if c = x then loop cs xs
                else None
        | _ -> None
    in loop literal_list lst

let parse_mul (lst: char list) : (int * char list) option =
    let open Option in
    let (>>=) = Option.bind in
    parse_literal "mul(" lst >>= fun(_, lst) ->
    parse_number lst >>= fun(v0, lst) ->
    parse_literal "," lst >>= fun(_, lst) ->
    parse_number lst >>= fun(v1, lst) ->
    parse_literal ")" lst >>= fun(_, lst) ->
    Some(v0 * v1, lst)


let part_1 str =
    let lst = str |> String.to_seq |> List.of_seq in
    let rec loop lst sum =
        match parse_mul lst with
        | Some(n, lst) -> loop lst (sum + n)
        | None -> 
            match lst with
            | [] -> sum
            | _ :: lst -> loop lst sum
    in loop lst 0

let part_2 acc str =
    let sum, enabled = acc in
    let lst = str |> String.to_seq |> List.of_seq in

    let rec loop lst sum enabled =
        match parse_literal "do()" lst with
        | Some(_, lst) -> loop lst sum true
        | None ->
            match parse_literal "don't()" lst with
            | Some(_, lst) -> loop lst sum false
            | None -> 
                match parse_mul lst with
                | Some(n, lst) -> 
                    if enabled then loop lst (sum+n) enabled
                    else loop lst sum enabled
                | None ->
                        match lst with
                        | [] -> (sum,enabled)
                        | _ :: lst -> loop lst sum enabled
    in loop lst sum enabled


let solve () =
    (* let input_str = "xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))" in *)
    (* let input_str = "xmul(2,4)%&mul[3,7]!@^do_not_mul(5,5)+mul(32,64]then(mul(11,8)mul(8,5))" in *)
    (* let input_arr = input_str |> String.to_seq |> List.of_seq in *)
    (* print_int (part_2 input_str) *)
    (* match parse_mul input_arr with *)
    (* | None -> Printf.printf "Function failed somwhere" *)
    (* | Some(num, lst) -> Printf.printf "Number: %d\nRemaining: %s\n" num (lst |> List.to_seq |> String.of_seq) *)
    (* match parse_literal "mul(" input_arr with *)
    (* | None -> Printf.printf "Function failed somwhere" *)
    (* | Some (_, lst) -> Printf.printf "Remaining: %s" (lst |> List.to_seq |> String.of_seq) *)
    (* match parse_number input_arr with *)
    (* | Some(num, lst) -> Printf.printf "Number: %d\nRemaining: %s\n" num (lst |> List.to_seq |> String.of_seq) *)
    (* | None -> Printf.printf "Function failed somewhere" *)
    let filename = "input/day03.txt" in
    let lines = Advent.read_lines filename in
    let sum, _ = List.fold_left part_2 (0,true) lines in
    Printf.printf "Sum of products: %d" sum

