open Base

let blank = (-1)

let to_filesystem cl =
    let generate_n_of_i n i =
        if n < 0 then raise (Invalid_argument "Negative iteration count")
        else
            let rec loop n acc =
                if n = 0 then acc
                else loop (n-1) (i :: acc)
            in loop n []
    in

    let rec loop cl_in cl_out index free_space =
        match cl_in with
        | [] -> cl_out
        | c :: cl_in ->
                let n = Advent.int_of_char_exn c in
                if free_space then
                    loop cl_in ((generate_n_of_i n blank) @ cl_out) 
                        index (not free_space)
                else
                    loop cl_in ((generate_n_of_i n index) @ cl_out) 
                        (index+1) (not free_space)
    in
    
    loop cl [] 0 false
        |> List.rev

let print_filesystem il =
    List.iter il ~f:begin fun i -> 
        if i=blank then Stdio.printf "." 
        else Stdio.printf "%d" i
    end;
    Stdio.print_endline ""

let checksum fs =
    let rec loop fs i sum =
        match fs with
        | [] -> sum
        | (-1) :: fs -> loop fs (i+1) sum
        | f :: fs -> loop fs (i+1) (f*i + sum)
    in loop fs 0 0


let pt1_compress fs =
    let fs = List.to_array fs in
    let rec loop i0 i1 =
        if i1 <= i0 then ()
        else if not(fs.(i0) = blank) then loop (i0+1) i1
        else if fs.(i1) = blank then loop i0 (i1-1)
        else begin
            Array.set fs i0 fs.(i1);
            Array.set fs i1 blank;
            loop (i0+1) (i1-1)
        end
    in
    loop 0 (Array.length fs - 1);
    Array.to_list fs

let pt1_solution cl =
    cl |> to_filesystem |> pt1_compress |> checksum



let file_sizes cl =
    let rec loop cl files index =
        match cl with
        | [] -> files
        | c :: cl ->
                let size = Advent.int_of_char_exn c in
                if index % 2 = 1 then
                    loop cl files (index+1)
                else begin
                    let new_node = (index/2, size) in
                    loop cl (new_node :: files) (index+1)
                end
    in loop cl [] 0

let blank_space_size fs i0 =
    let rec loop i =
        if i >= Array.length fs then i-i0
        else if fs.(i) = blank then loop (i+1)
        else i-i0
    in loop i0

let file_fit files size =
    let rec loop files =
        match files with
        | [] -> None
        | (i, is) :: files ->
                if is <= size then
                    Some (i, is)
                else
                    loop files
    in loop files

let move_files fs i0 (file_id, file_size) =
    (* erase the old file *)
    fs |> Array.to_list |> print_filesystem;
    Stdio.printf "Moving %i to %i\n" file_id i0;
    fs |> 
        Array.map ~f:begin 
            fun id -> 
                if id = file_id then blank 
                else id
        end 
        |> 
        Array.mapi ~f:begin
            fun i id ->
                if i0 <= i && i < i0 + file_size then file_id
                else id
        end

let pt2_compress cl =
    let files = file_sizes cl in
    let fs = to_filesystem cl |> Array.of_list in

    let rec loop (files:(int*int) list) fs i =
        if i >= Array.length fs then 
            fs
        else if not(fs.(i) = blank) then begin
            loop files fs (i+1)
        end
        else begin
            let blank_size = blank_space_size fs i in
            let file = file_fit files blank_size in
            match file with
            | None -> loop files fs (i+1)
            | Some (file_index, file_size) -> begin
                let fs = move_files fs i (file_index,file_size) in
                let files = List.Assoc.remove files ~equal:(=) file_index in
                loop files fs (i+1)
            end
        end
    in
    loop files fs 0 |> Array.to_list


let pt2_solution cl =
    cl |> pt2_compress |> fun fs -> print_filesystem fs; checksum fs

let solve () =
    let filename = "input/day09_test.txt" in
    (* let filename = "input/day09.txt" in *)
    let lines = Advent.read_lines filename in
    (* let lines = ["54321"] in *)
    let cl = List.map lines ~f:String.to_list
        |> Stdlib.List.flatten in
    Stdio.printf "Initial: ";
    cl |> to_filesystem |> print_filesystem;

    let sol = pt1_solution cl in
    Stdio.printf "The new checksum is %d\n" sol;

    let sol = pt2_solution cl in
    Stdio.printf "The optimized checksum is %d\n" sol;
    ()
