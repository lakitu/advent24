open Base

let process_file lines =
    lines
    |> List.fold_left ~init:"" ~f:(^)
    |> String.split ~on:' '
    |> List.map ~f:Int.of_string

let num_digits num =
    if num = 0 then 1
    else
        num
        |> Int.to_float
        |> Float.log10
        |> Float.to_int
        |> (+) 1

let split_num num =
    let ndigits = num_digits num / 2 in
    let split_factor = Int.pow 10 ndigits in
    (num / split_factor, num % split_factor)

let process_stone num =
    if num=0 then
        [1]
    else if num_digits num % 2 = 0 then 
        let front, back = split_num num in
        [front; back]
    else
        [num * 2024]

let blink stones =
    stones
    |> List.map ~f:process_stone
    |> Stdlib.List.flatten


let pt1_solution stones =
    let rec loop stones i =
        if i = 0 then 
            stones
        else 
            loop (blink stones) (i-1)
    in 
    loop stones 25
    |> List.length

let pt2_solution stones =
    let rec loop i stones =
        if i = 0 then
            stones
        else
            let new_stones = Hashtbl.create (module Int) in
            Hashtbl.to_alist stones
            |> List.iter ~f:begin fun (key, cnt) ->
                List.iter (process_stone key) ~f:begin fun stone ->
                    Hashtbl.update new_stones stone ~f:begin fun data ->
                        match data with
                        | Some cnt' -> cnt+cnt'
                        | None -> cnt
                    end
                end
            end;
            loop (i-1) new_stones
    in
    stones
    |> List.map ~f:begin fun stone -> (stone, 1) end
    |> Hashtbl.of_alist_exn (module Int)
    |> loop 75
    |> Hashtbl.to_alist
    |> List.fold ~init:0 ~f:begin fun acc (_, data) -> acc + data end



let solve () =
    let filename = "input/day11.txt" in
    (* let filename = "input/day11_test.txt" in *)
    let lines = Advent.read_lines filename in
    let stones = process_file lines in

    let sol = pt1_solution stones in
    Stdio.printf "There are %d stones in the first solution\n" sol;

    let sol = pt2_solution stones in
    Stdio.printf "There are %d stones in the second solution\n" sol
