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

let build_grid (lines: string list) : char array array =
    let lines = List.to_array lines in
    let str_to_char_arr str = str |> String.to_list |> Array.of_list in 
    Array.map lines ~f:str_to_char_arr

(** f should accept input of type (row, col) **)
let grid_foldi (grid: 'a array array) ~(init:'b) ~f =
    let h = Array.length grid in
    let rec row_loop row acc =
        if row >= h then acc
        else
            let w = Array.length grid.(row) in
            let rec col_loop col acc =
                if col >= w then acc
                else
                    let c = grid.(row).(col) in
                    col_loop (col+1) (f (row, col) c acc)
            in
            let acc = col_loop 0 acc in
            row_loop (row+1) acc
    in
    row_loop 0 init

let grid_map (grid: 'a array array) ~(f:'a -> 'b) =
    Array.map grid ~f:begin fun row ->
        Array.map row ~f:f
    end
;;

let print_list lst ~pfun =
    Stdio.printf "[";
    List.iter lst ~f:begin fun v ->
        pfun v; Stdio.printf ";"
    end;
    Stdio.printf "]\n"

let print_int_list lst =
    print_list lst ~pfun:(Stdio.printf "%d")

let print_grid (grid: 'a array array) ~(pf:'a -> unit) =
    Array.iter grid ~f:(fun row ->
        let () = Array.iter row ~f:pf in
        Stdio.printf "\n"
    )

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
