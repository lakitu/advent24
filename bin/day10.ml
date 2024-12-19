open Base

let get_trailheads grid =
    Advent.grid_foldi grid ~init:[] ~f:begin
        fun (row, col) c acc ->
            if c = 0 then (row, col) :: acc
            else acc
    end

let in_bounds grid coord =
    let row, col = coord in
    let width, height = Array.length grid, Array.length grid.(0) in
    row >= 0 && row < width && col >= 0 && col < height

let get_valid_moves grid (row, col) =
    [(row-1,col);(row+1,col);(row,col-1);(row,col+1)] 
        |> List.filter ~f:(in_bounds grid)
        |> List.filter ~f:begin fun (new_row, new_col) ->
                let curr_elevation = grid.(row).(col) in
                let new_elevation = grid.(new_row).(new_col) in
                new_elevation - curr_elevation = 1
        end

let coord_to_int grid c0 =
    let w = Array.length grid in
    let row, col = c0 in
    row * w + col

let int_to_coord grid i =
    let w = Array.length grid in
    (i/w, i%w)

let score_trailhead grid trailhead =
    let rec explore (row, col) =
        if grid.(row).(col) = 9 then [(row,col)]
        else begin
            let valid_moves = get_valid_moves grid (row, col) in
            let exploration =
                List.map valid_moves ~f:explore
                |> List.filter ~f:(fun v -> List.is_empty v |> not)
                |> Stdlib.List.flatten
                |> List.map ~f:(coord_to_int grid)
                |> Hash_set.of_list (module Int)
                |> Hash_set.to_list
                |> List.map ~f:(int_to_coord grid)
            in
            exploration
        end
    in
    explore trailhead |> List.length

let rate_trailhead grid trailhead =
    let rec explore (row, col) =
        if grid.(row).(col) = 9 then [(row,col)]
        else begin
            let valid_moves = get_valid_moves grid (row, col) in
            let exploration =
                List.map valid_moves ~f:explore
                |> List.filter ~f:(fun v -> List.is_empty v |> not)
                |> Stdlib.List.flatten
            in
            exploration
        end
    in
    explore trailhead |> List.length

let pt1_solution grid =
    grid 
                |> get_trailheads
                |> List.map ~f:(score_trailhead grid)
                |> List.fold_left ~init:0 ~f:(+)

let pt2_solution grid =
    grid 
                |> get_trailheads
                |> List.map ~f:(rate_trailhead grid)
                |> List.fold_left ~init:0 ~f:(+)


let solve () =
    (* let filename = "input/day10.txt" in *)
    let filename = "input/day10_test.txt" in
    let lines = Advent.read_lines filename in
    let grid = lines 
        |> Advent.build_grid 
        |> Advent.grid_map ~f:Advent.int_of_char_exn in
    
    let sol = pt1_solution grid in
    Stdio.printf "Part 1 solution: %d\n" sol;

    let sol = pt2_solution grid in
    Stdio.printf "Part 2 solution: %d\n" sol

