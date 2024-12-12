let read_lines filename =
  let ic = open_in filename in  (* Open the file for reading *)
  let rec read_lines_rec () =
    try
      let line = input_line ic in  (* Read a line *)
      line :: read_lines_rec ()    (* Add the line to the list *)
    with End_of_file ->           (* End of file reached *)
      close_in ic;                (* Close the file *)
      []                           (* Return empty list *)
  in
  read_lines_rec ();             (* Call the recursive function *)
;;

let print_int_array arr =
    let () = Printf.printf "[" in
    let () = List.iter (Printf.printf "%d;") arr in
    Printf.printf "]\n"
;;

let int_of_ascii code = 
    match code >= 48 && code <= 57 with
    | true -> Some(code - 48)
    | false -> None

let int_of_bool b =
    if b = true then 1
    else 0

let add_int_bool i b =
    i + (int_of_bool b)
;;

let parse_number (lst:char list) : (int * char list) option =
    let rec loop acc lst =
        match lst with
        | [] -> Option.map (fun acc -> (acc,[])) acc 
        | ch :: lst ->
            match ch |> int_of_char |> int_of_ascii with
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
;;
