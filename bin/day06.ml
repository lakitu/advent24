open Base

let get_guard (grid: char array array) =
    Array.fold_result grid ~init:(0,0) ~f:(fun (_,y) row ->
        let found = Array.findi row ~f:(fun _ c -> Char.equal c '^') in
        match found with
        | Some (x, _) -> Error(x,y) 
        | None -> Ok(0,y+1)
    )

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

let check_left x y grid =
    let width, _ = get_width_height grid in
    x-1 >= 0 && x+1 < width && y-1 >= 0
    && not(Char.equal grid.(y).(x-1) '#')
    && Char.equal grid.(y-1).(x) '^'
    && Char.equal grid.(y).(x+1) '<' 
let check_right x y grid =
    let width, height = get_width_height grid in
    x-1 >= 0 && x+1 < width && y+1 < height
    && not(Char.equal grid.(y).(x+1) '#')
    && Char.equal grid.(y+1).(x) 'v'
    && Char.equal grid.(y).(x-1) '>' 
let check_up x y grid =
    let width, height = get_width_height grid in
    y-1 >= 0 && y+1 < height && x+1 < width
    && not(Char.equal grid.(y-1).(x) '#')
    && Char.equal grid.(y+1).(x) '^'
    && Char.equal grid.(y).(x+1) '>' 
let check_down x y grid =
    let _, height = get_width_height grid in
    y-1 >= 0 && y+1 < height && x-1 >= 0
    && not(Char.equal grid.(y+1).(x) '#')
    && Char.equal grid.(y-1).(x) 'v'
    && Char.equal grid.(y).(x-1) '<'

let count_obstruction_locations x y grid =
    let funs = [check_left; check_right; check_up; check_down] in
    let () = Stdio.printf "(%d, %d)\n" x y in
    List.fold funs ~init:0 ~f:(fun acc curr -> 
        acc + (Advent.int_of_bool (curr x y grid)))


let pt2_solution (grid: char array array) (x:int) (y:int) =
    let height = Array.length grid in
    let width = Array.length grid.(0) in
    let rec loop x y dir count =
        let dx, dy = dir_to_dxdy dir in
        if in_bounds (x+dx) (y+dy) width height |> not then
            count
        else if Char.equal grid.(y+dy).(x+dx) '#' then (* about to hit a block *)
            let () = draw_point grid x y '+' in
            loop x y (rotate dir) count 
        else if Char.equal grid.(y+dy).(x+dx) '.' |> not then (* already visited *)
            let x, y = (x+dx, y+dy) in
            let () = draw_point grid x y '+' in
            let obstructions = count_obstruction_locations x y grid in
            loop x y dir (count + obstructions) 
        else (* in bounds *)
            let symbol = (match dir with
            | UP -> '^'
            | DOWN -> 'v'
            | RIGHT -> '>'
            | LEFT -> '<') in
            let () = draw_point grid (x+dx) (y+dy) symbol in
            loop (x+dx) (y+dy) dir count 
    in let () = draw_point grid x y '^' in
    loop x y UP 0


let solve () =
    let filename = "input/day06_test.txt" in
    (* let filename = "input/day06.txt" in *)
    let lines = Advent.read_lines filename |> Array.of_list in
    let grid = build_grid lines in
    match get_guard grid with
    | Error (x,y) -> 
            (* let () = Stdio.printf "Guard moves %d steps\n" (pt1_solution grid x y) in *)
            let sol = pt2_solution grid x y in
            let () = Array.iter grid ~f:(fun ca -> (* draw the grid *)
                let str = Array.fold ca ~init:"" ~f:(fun acc ch ->
                    String.append acc (Char.to_string ch)) in
                Stdio.print_endline str) in
            Stdio.print_endline (Int.to_string sol)
            (* Stdio.print_endline (Int.to_string (pt2_solution grid)) *)
            (* List.iter intersections ~f:(fun (x,y) -> Stdio.printf "(%d, %d)\n" x y) *)
    | Ok(x,y) -> Stdio.printf "Failed to find guard at (%d,%d)\n" x y

