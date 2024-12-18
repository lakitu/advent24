open Base

let load_antennae grid =
    let antennae = Hashtbl.create (module Char) in
    Array.iteri grid ~f:(fun y row ->
        Array.iteri row ~f:(fun x c ->
            if not (Char.equal c '.') then
                let coords_opt = Hashtbl.find antennae c in
                match coords_opt with
                | None -> Hashtbl.set antennae ~key:c ~data:[(x,y)]
                | Some coords -> Hashtbl.set antennae ~key:c ~data:((x,y)::coords)
        )
    );
    Hashtbl.to_alist antennae

let get_middle_antinodes a0 a1 =
    let x0, y0 = a0 in
    let x1, y1 = a1 in
    let dx, dy = x1-x0, y1-y0 in
    let mx_f, my_f = (Float.of_int dx) /. 3., (Float.of_int dy) /. 3. in
    let mx, my = Int.of_float mx_f, Int.of_float my_f in
    let ( =. ) = fun f0 i1 -> Float.equal f0 (Float.of_int i1) in
    if mx_f =. mx && my_f =. my then
        [(x0+mx, y0+my); (x1-mx, y1-my)]
    else
        []

let get_antinodes a0 a1 =
    let x0,y0 = a0 in
    let x1,y1 = a1 in
    let dx,dy = x1-x0, y1-y0 in
    (* a1+d, a0-d *)
    let lst = [(x1+dx,y1+dy); (x0-dx,y0-dy); ] in
    lst @ (get_middle_antinodes a0 a1)

let in_bounds (width,height) (x,y) =
    x >= 0 && x < width && y >= 0 && y < height

let pt1_solution grid =
    let antennae = load_antennae grid in
    let height = Array.length grid in
    let width = Array.length grid.(0) in
    let coord_to_int (x,y) = y * height + x in
    let antinodes = Hash_set.create (module Int) in

    let identify_antinodes (coords: (int*int) list) =
        let rec loop coords antinodes =
            match coords with
            | [] -> Stdlib.List.flatten antinodes
            | c0 :: coords -> 
                    let new_antinodes = List.map coords ~f:(get_antinodes c0) in
                    loop coords (new_antinodes :: antinodes)
        in loop coords [] |> Stdlib.List.flatten
    in
    List.map antennae 
        ~f:(fun (_,coords) -> identify_antinodes coords) 
        |> Stdlib.List.flatten
        |> List.filter ~f:(in_bounds (width,height))
        |> List.map ~f:coord_to_int
        |> List.iter ~f:(Hash_set.add antinodes);
    Hash_set.length antinodes


let get_harmonic_antinodes ~dim:(width,height) a0 a1 =
    let lst = get_middle_antinodes a0 a1 in
    let x0, y0 = a0 in
    let x1, y1 = a1 in
    let dx, dy = x1-x0, y1-y0 in
    let rec loop (xi,yi) (dx,dy) nodes =
        if not(in_bounds (width,height) (xi,yi)) then
            nodes
        else
            loop (xi+dx,yi+dy) (dx,dy) ((xi,yi)::nodes)
    in
    (loop a0 (dx,dy) []) @ (loop a0 (-dx,-dy) []) @ lst

let pt2_solution grid =
    let antennae = load_antennae grid in
    let height = Array.length grid in
    let width = Array.length grid.(0) in
    let coord_to_int (x,y) = y * height + x in
    let antinodes = Hash_set.create (module Int) in
        
    let identify_antinodes (coords: (int*int) list) =
        let rec loop coords antinodes =
            match coords with
            | [] -> Stdlib.List.flatten antinodes
            | c0 :: coords ->
                    let new_antinodes = List.map coords 
                        ~f:(get_harmonic_antinodes ~dim:(width,height) c0) in
                    loop coords (new_antinodes @ antinodes)
        in loop coords []
    in
    List.map antennae
        ~f:(fun (_,coords) -> identify_antinodes coords)
        |> Stdlib.List.flatten
        |> List.filter ~f:(in_bounds (width,height))
        |> List.map ~f:coord_to_int
        |> List.iter ~f:(Hash_set.add antinodes);
    Hash_set.length antinodes

let solve () =
    (* let filename = "input/day08_test.txt" in *)
    let filename = "input/day08.txt" in
    let lines = Advent.read_lines filename in
    let grid = Advent.build_grid (Array.of_list lines) in

    let sol = pt1_solution grid in
    Stdio.printf "There are %d antinodes\n" sol;

    let sol = pt2_solution grid in
    Stdio.printf "There are %d antinodes using the harmonic algorithm" sol;
    ()
