open Base

(* First convert grid of chars to grid of ints with ids *)
(* then iterate through each id to make perimeter thing *)
(* then iterate through each id to find area *)

let make_id_grid cgrid =
    let h, w = Advent.grid_size cgrid in
    let id_grid = Array.make_matrix (-1) ~dimx:w ~dimy:h in

    let rec loop id (row, col) =
        if col >= w then
            loop id (row+1, 0)
        else if row >= h then
            ()
        else
            let c = cgrid.(row).(col) in
            let id' = [row-1,col; row,col-1]
            |> List.filter ~f:(Advent.in_bounds cgrid)
            |> List.fold ~init:None ~f:begin fun acc (row', col') -> 
                match acc with
                | Some i -> Some i
                | None ->
                        if Char.equal cgrid.(row').(col') c then
                            Some (id_grid.(row').(col'))
                        else
                            None
            end
            in
            match id' with
            | Some id' ->
                    Advent.grid_set id_grid (row, col) id';
                    loop id (row, col+1)
            | None ->
                    Advent.grid_set id_grid (row, col) id;
                    loop (id+1) (row, col+1)
    in
    loop 0 (0,0);
    id_grid

let clean_id_grid cgrid id_grid =
    let h, w = Advent.grid_size cgrid in
    let rec loop (row, col) id_grid =
        if col >= w then
            loop (row+1, 0) id_grid
        else if row >= h then
            id_grid
        else
            let c = cgrid.(row).(col) in
            let id = id_grid.(row).(col) in
            let replace = 
                [row-1,col; row+1,col; row,col-1; row,col+1]
                |> List.filter ~f:(Advent.in_bounds cgrid)
                |> List.find ~f:begin fun (row', col') ->
                        Char.equal cgrid.(row').(col') c
                        && not(id_grid.(row').(col') = id)
                end in
            match replace with
            | None -> loop (row, col+1) id_grid
            | Some (row', col') -> begin
                    let id' = id_grid.(row').(col') in
                    let id_grid = Advent.grid_map id_grid ~f:begin
                        fun i ->
                            if i = id' then id
                            else i
                    end in
                    loop (row, col+1) id_grid
            end
    in
    loop (0, 0) id_grid

let calculate_areas id_grid =
    let h = Hashtbl.create (module Int) in
    Advent.grid_iter id_grid ~f:begin fun i ->
        Hashtbl.incr h i
    end;
    h

let calculate_perimeters id_grid =
    let h = Hashtbl.create (module Int) in
    Advent.grid_iteri id_grid ~f:begin fun (row, col) id ->
        [row-1,col; row+1,col; row,col-1; row,col+1]
        |> List.iter ~f:begin fun (row', col') ->
                if not(Advent.in_bounds id_grid (row', col')) then
                    Hashtbl.incr h id
                else if not(id_grid.(row').(col') = id) then
                    Hashtbl.incr h id
        end
    end;
    h

let calculate_sides id_grid =
    let corner_count (row, col) =
        let open Advent in
        let is_different (row, col) (row', col') =
            not(in_bounds id_grid (row', col')) || 
            not(id_grid.(row).(col) = id_grid.(row').(col')) in
        let inside_corners = 
            List.fold cardinal_directions ~init:0 ~f:begin fun acc dir ->
                let s = dir |> dir_to_coord 
                            |> coord_add (row, col) 
                            |> is_different (row, col) in
                let s' = dir |> rotate
                             |> dir_to_coord
                             |> coord_add (row, col)
                             |> is_different (row, col) in
                int_of_bool (s && s') + acc
            end in
        let outside_corners =
            List.fold cardinal_directions ~init:0 ~f:begin fun acc dir ->
                let adj = dir |> dir_to_coord |> coord_add (row, col) 
                                |> is_different (row, col) |> not in
                let adj' = dir |> rotate |> dir_to_coord |> coord_add (row, col)
                                 |> is_different (row, col) |> not in
                let diag = coord_add (dir_to_coord dir) (rotate dir |> dir_to_coord)
                            |> coord_add (row, col)
                            |> is_different (row, col) in
                let has_outside_corner = adj && adj' && diag in
                int_of_bool (has_outside_corner) + acc
            end
        in inside_corners + outside_corners
    in
    let h = Hashtbl.create (module Int) in
    Advent.grid_iteri id_grid ~f:begin fun (row, col) id ->
        Hashtbl.incr h id ~by:(corner_count (row, col))
    end;
    h

let calculate_cost_pt1 id_grid =
    let areas = calculate_areas id_grid in
    let perimeters = calculate_perimeters id_grid in
    Hashtbl.fold areas ~init:0 ~f:begin fun ~key:id ~data:area cost ->
        let perimeter = Hashtbl.find_exn perimeters id in
        cost + (area * perimeter)
    end

let calculate_cost_pt2 id_grid =
    let areas = calculate_areas id_grid in
    let sides = calculate_sides id_grid in
    Hashtbl.fold areas ~init:0 ~f:begin fun ~key:id ~data:area cost ->
        let side = Hashtbl.find_exn sides id in
        cost + (area * side)
    end


let pt1_solution grid =
    grid |> make_id_grid |> clean_id_grid grid |> calculate_cost_pt1
        
let pt2_solution grid =
    grid |> make_id_grid |> clean_id_grid grid |> calculate_cost_pt2

let solve () =
    let filename = "input/day12.txt" in
    (* let filename = "input/day12_test.txt" in *)
    let lines = Advent.read_lines filename in
    let grid = Advent.build_grid lines in

    (* grid |> make_id_grid |> clean_id_grid grid |> Advent.print_grid ~pf:(Stdio.printf "%02d "); *)

    let sol = pt1_solution grid in
    Stdio.printf "The cost of fencing is %d\n" sol;

    let sol = pt2_solution grid in
    Stdio.printf "The bulk price of fencing is %d\n" sol
