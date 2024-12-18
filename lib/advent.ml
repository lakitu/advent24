open Base

let read_lines filename =
  let ic = Stdlib.open_in filename in
  let rec read_lines_rec () =
    try
      let line = Stdlib.input_line ic in
      line :: read_lines_rec ()
    with End_of_file ->
      Stdlib.close_in ic;
      []
  in read_lines_rec ()

let build_grid (lines: string array) : char array array =
    let str_to_char_arr str = str |> String.to_list |> Array.of_list in 
    Array.map lines ~f:str_to_char_arr
;;

let print_int_list arr =
    Stdio.printf "[";
    List.iter arr ~f:(Stdio.printf "%d;");
    Stdio.printf "]\n"

let print_grid (grid: 'a array array) ~(pf:'a -> unit) =
    Array.iter grid ~f:(fun row ->
        let () = Array.iter row ~f:pf in
        Stdio.printf "\n"
    ); Stdio.print_endline ""

let print_char_list cl =
    List.iter cl ~f:(Stdio.printf "%c");
    Stdio.print_endline ""
;;

let int_of_ascii code = 
    match code >= 48 && code <= 57 with
    | true -> Some(code - 48)
    | false -> None

let int_of_ascii_exn code =
    match int_of_ascii code with
    | Some n -> n
    | None -> raise (Invalid_argument "Char code not representative of an int")

let int_of_char c =
    c |> Char.to_int |> int_of_ascii
let int_of_char_exn c =
    c |> Char.to_int |> int_of_ascii_exn

let int_of_bool = Bool.to_int

let add_int_bool i b =
    i + (int_of_bool b)
;;

let parse_number (lst:char list) : (int * char list) option =
    let rec loop acc lst =
        match lst with
        | [] -> Option.map ~f:(fun acc -> (acc,[])) acc 
        | ch :: lst ->
            match ch |> Char.to_int |> int_of_ascii with
            | None -> Option.map ~f:(fun acc -> acc, ch::lst) acc
            | Some num -> 
                    let acc = Option.value ~default:0 acc in
                    loop (Some(10*acc+num)) lst
    in loop None lst

let parse_literal (literal:string) (lst: char list) : (unit * char list) option =
    let literal_list = String.to_list literal in
    let rec loop ll cl =
        match ll, cl with
        | [], _ -> Some ((), cl)
        | c :: cs, x :: xs ->
                if Char.equal c x then loop cs xs
                else None
        | _ -> None
    in loop literal_list lst
;;

(* unwraps list of type 'a option list. if any is type None, returns [] *)
let unwrap (lst: 'a option list) : 'a list =
    let rec loop lst acc =
        match lst with
        | [] -> List.rev acc
        | Some(v) :: lst -> loop lst (v :: acc)
        | None :: _ -> []
    in loop lst [] 
;;
