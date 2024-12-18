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

let get_width_height grid =
    (Array.length grid.(0), Array.length grid)

let print_grid (grid: char array array) =
    Array.iter grid ~f:(fun row ->
        let () = Array.iter row ~f:(fun c -> Stdio.printf "%c" c) in
        Stdio.printf "\n"
    ); Stdio.print_endline ""


type direction = UP | RIGHT | DOWN | LEFT
let dir_eq dir0 dir1 =
    match dir0, dir1 with
    | UP, UP -> true
    | RIGHT, RIGHT -> true
    | LEFT, LEFT -> true
    | DOWN, DOWN -> true
    | _, _ -> false
let dir_to_str dir =
    match dir with
    | UP -> "UP"
    | RIGHT -> "RIGHT"
    | DOWN -> "DOWN"
    | LEFT -> "LEFT"
let dir_to_int dir =
    match dir with
    | UP -> 0
    | RIGHT -> 1
    | DOWN -> 2
    | LEFT -> 3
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
let in_bounds grid x y =
    let width, height = get_width_height grid in
    x >= 0 && x < width && y >= 0 && y < height
let draw_point grid (x,y) symbol =
    let row = grid.(y) in
    let () = Array.set row (x) symbol in
    ()

let pt1_solution (grid: char array array) (gx,gy) =
    let visited = Hash_set.create (module Int) in
    let coord_to_key x y = (Array.length grid) * y + x in

    let rec loop x y dir =
        let dx, dy = dir_to_dxdy dir in
        let x', y' = x+dx, y+dy in
        Hash_set.add visited (coord_to_key x y);

        if not(in_bounds grid x' y') then
            Hash_set.length visited
        else if Char.equal grid.(y').(x') '#' then
            loop x y (rotate dir) 
        else
            loop x' y' dir 
    in loop gx gy UP


let check_for_loop (grid: char array array) ~obstruction:(ox,oy) ~position:(x0,y0) ~direction:dir0 =
    let grid = Array.copy_matrix grid in
    let () = Array.set grid.(oy) ox '#' in

    let coord_to_key x y dir = 4 * ((Array.length grid) * y + x) + (dir_to_int dir) in
    let visited = Hashtbl.create (module Int) in
    
    let rec loop (x,y) dir =
        let dx, dy = dir_to_dxdy dir in
        let x', y' = x+dx, y+dy in

        if not(in_bounds grid x' y') then
            false
        else if Char.equal grid.(y').(x') '#' then
            loop (x,y) (rotate dir)
        else begin
            let key = coord_to_key x' y' dir in
            let count = Hashtbl.find visited key |> Option.value ~default:0 in
            if count >= 4 then
                true
            else begin
                Hashtbl.set visited ~key:key ~data:(count+1);
                loop (x',y') dir
            end
        end
    in loop (x0,y0) dir0


let pt2_solution (grid: char array array) (x0,y0) =
    let valid_obstructions = Hash_set.create (module Int) in
    let coord_to_key x y = (Array.length grid) * y + x in

    let rec loop x y dir =
        let dx, dy = dir_to_dxdy dir in
        let x', y' = x+dx, y+dy in
        if not (in_bounds grid x' y') then begin
            Hash_set.remove valid_obstructions (coord_to_key x0 y0);
            Hash_set.length valid_obstructions 
        end
        else if Char.equal grid.(y').(x') '#' then
            loop x y (rotate dir)
        else if Hash_set.mem valid_obstructions (coord_to_key x' y') then
            loop x' y' dir
        else begin
            let valid_obstruction = check_for_loop grid
                ~obstruction:(x',y') ~position:(x,y) ~direction:dir in
            if valid_obstruction then
                Hash_set.add valid_obstructions (coord_to_key x' y');
            loop x' y' dir
        end
    in loop x0 y0 UP


let solve () =
    (* let filename = "input/day06_test.txt" in *)
    let filename = "input/day06.txt" in
    let lines = Advent.read_lines filename |> Array.of_list in
    let grid = build_grid lines in
    let gx,gy = get_guard grid in
    draw_point grid (gx,gy) '.';
    (* print_grid grid; *)

    let sol = pt1_solution (Array.copy_matrix grid) (gx,gy) in
    Stdio.printf "Guard moves %d steps\n" sol;

    let sol = pt2_solution (Array.copy_matrix grid) (gx,gy) in
    Stdio.printf "There are %d possible obstruction locations\n" sol;

