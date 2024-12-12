open Base

exception GuardNotFound
let get_guard (grid: char array array) =
    let g = Array.fold_result grid ~init:(0,0) ~f:(fun (_,y) row ->
        let found = Array.findi row ~f:(fun _ c -> Char.equal c '^') in
        match found with
        | Some (x, _) -> Error(x,y) 
        | None -> Ok(0,y+1)
    )
    in match g with
    | Error(x,y) -> x,y
    | Ok(_,_) -> raise GuardNotFound

let build_grid (lines: string array) : char array array =
    let str_to_char_arr str = str |> String.to_list |> Array.of_list in 
    Array.map lines ~f:str_to_char_arr


type direction = UP | RIGHT | DOWN | LEFT
let dir_to_dxdy dir =
    match dir with
    | UP -> (0, -1)
    | RIGHT -> (1, 0)
    | DOWN -> (0, 1)
    | LEFT -> (-1, 0)
let rotate dir =
    match dir with
    | UP -> RIGHT
    | RIGHT -> DOWN
    | DOWN -> LEFT
    | LEFT -> UP
let in_bounds x y width height =
    x >= 0 && x < width && y >= 0 && y < height
let draw_point grid x y symbol =
    let row = grid.(y) in
    let () = Array.set row (x) symbol in
    ()

let pt1_solution (grid: char array array) x y =
    let height = Array.length grid in
    let width = Array.length (grid.(0)) in
    let rec loop x y dir count =
        let dx, dy = dir_to_dxdy dir in
        if in_bounds (x+dx) (y+dy) width height |> not then
            count
        else if Char.equal grid.(y+dy).(x+dx) '#' then (* about to hit a block *)
            loop x y (rotate dir) count
        else if Char.equal grid.(y+dy).(x+dx) 'X' then (* already visited *)
            loop (x+dx) (y+dy) dir count
        else (* in bounds *)
            let () = draw_point grid (x+dx) (y+dy) 'X' in
            (* let row = grid.(y+dy) in *)
            (* let () = Array.set row (x+dx) 'X' in *)
            loop (x+dx) (y+dy) dir (count+1)
    in let () = draw_point grid x y 'X' 
    (* in let () = Array.set (grid.(y)) (x) 'X' (* set the starting position to X *) *)
    in loop x y UP 1

let get_width_height grid =
    (Array.length grid.(0), Array.length grid)

(* converts array values to encoded chars *)
let right_shift a b = Int.shift_right b a
let direction_to_int dir =
    match dir with
    | UP -> Int.shift_left 1 1
    | RIGHT -> Int.shift_left 1 2
    | DOWN -> Int.shift_left 1 3
    | LEFT -> Int.shift_left 1 4
let direction_to_char dir =
    let i = direction_to_int dir
    in Char.of_int_exn i

let add_direction_point grid x y dir =
    let i = direction_to_int dir in
    let old_i = grid.(y).(x) |> Char.to_int in
    let new_i = i + old_i in
    let c = Char.of_int_exn new_i in
    draw_point grid x y c

let is_unvisited c =
    c |> Char.to_int |> (=) 0
let is_block c =
    c |> Char.to_int |> (=) 1
let is_up c =
    c |> Char.to_int |> right_shift 1 |> (=) 1
let is_right c =
    c |> Char.to_int |> right_shift 2 |> (=) 1
let is_down c =
    c |> Char.to_int |> right_shift 3 |> (=) 1
let is_left c =
    c |> Char.to_int |> right_shift 4 |> (=) 1


exception InvalidCharacterInFile
let build_grid_pt2 (lines: string array) : char array array * (int * int) =
    let str_to_char_arr str = 
        str 
        |> String.to_list 
        |> Array.of_list
        |> Array.map ~f:(fun c ->
                match c with
                | '.' -> Char.of_int_exn 0
                | '#' -> Char.of_int_exn 1
                | '^' -> '^'
                | _ -> raise InvalidCharacterInFile) in
    let grid = Array.map lines ~f:str_to_char_arr in
    let guard_x, guard_y = get_guard grid in
    let () = draw_point grid guard_x guard_y (direction_to_char UP) in
    (grid, (guard_x, guard_y))

let pt2_solution (grid: char array array) (x:int) (y:int) =
    let height = Array.length grid in
    let width = Array.length grid.(0) in
    let rec loop x y dir count =
        let dx, dy = dir_to_dxdy dir in
        (* Check if out of bounds *)
        if not(in_bounds (x+dx) (y+dy) width height) then
            count
        else if is_block grid.(y+dy).(x+dx) then
            let () = add_direction_point grid x y dir in
            let dir = rotate dir in
            let () = add_direction_point grid x y dir in
            loop x y dir count 
        else
            (* TODO: check if loop is possible; if so, count += 1 *)
            let () = add_direction_point grid (x+dx) (y+dy) dir in
            loop (x+dx) (y+dy) dir count
    in loop x y UP 0


let solve () =
    let filename = "input/day06_test.txt" in
    (* let filename = "input/day06.txt" in *)
    let lines = Advent.read_lines filename |> Array.of_list in
    let grid = build_grid lines in
    let x,y = get_guard grid in
    let () = Stdio.printf "Guard moves %d steps\n" (pt1_solution grid x y) in

    let grid, (x, y) = build_grid_pt2 lines in
    let sol = pt2_solution grid x y in
    let () = Stdio.printf "There are %d possible obstruction locations" sol in
    let () = Array.iter grid ~f:(fun ca -> (* draw the grid *)
        let str = Array.fold ca ~init:"" ~f:(fun acc ch ->
            String.append acc (Char.to_string ch)) in
        Stdio.print_endline str) in
    ()

