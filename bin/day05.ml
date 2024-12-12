type rule = int * int

(* unwraps list of type 'a option list. if any is type None, returns [] *)
let unwrap (lst: 'a option list) : 'a list =
    let rec loop lst acc =
        match lst with
        | [] -> List.rev acc
        | Some(v) :: lst -> loop lst (v :: acc)
        | None :: _ -> []
    in loop lst [] 


let parse_rule (str: string) : rule option =
    let lst = str |> String.to_seq |> List.of_seq in
    
    let open Option in
    let (>>=) = Option.bind in
    Advent.parse_number lst >>= fun(v0, lst) ->
    Advent.parse_literal "|"  lst >>= fun(_, lst) ->
    Advent.parse_number lst >>= fun(v1, _) ->
    Some(v0, v1)


let parse_update (str: string) : int list =
    str
    |> String.split_on_char ','
    |> List.map int_of_string_opt
    |> unwrap


let valid_pages (rules: rule list) v0 v1 : bool =
    List.exists (fun rule -> let x, y = rule in x=v1 && y=v0) rules |> not


let valid_order (rules: rule list) (update: int list) : bool =
    let rec loop update =
        match update with
        | [] -> true
        | pg :: update -> List.for_all (valid_pages rules pg) update && loop update
    in loop update


(* have to build a graph. fucking hell man *)
let solve () =
    let filename = "input/day05.txt" in
    let lines = Advent.read_lines filename in
    let rules = lines |> List.map parse_rule |> List.filter Option.is_some |> unwrap in
    let updates = lines |> List.map parse_update |> List.filter (fun update -> List.is_empty update |> not) in
    let valid_count = List.fold_left (fun acc update -> Advent.add_int_bool acc (valid_order rules update)) 0 updates in
    let () = Printf.printf "Number of rules: %d\nNumber of updates: %d\n" (List.length rules) (List.length updates) in
    Printf.printf "Number of valid counts: %d" valid_count
    
(* let rules = [(0,1);(1,2);(2,3)] in
let updates = [[0;1;2];[0;2;1]] in
(* print_endline (valid_pages rules 2 0 |> string_of_bool) *)
let valid_count = List.fold_left (fun acc update -> acc + (valid_order rules update |> Advent.int_of_bool)) 0 updates in
Printf.printf "Number of valid counts: %d" valid_count *)
