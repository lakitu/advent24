open Base

type input =
    | Button of (int * int)
    | Prize of (int * int)

let parse_problem lines =
    let open Advent in
    let open Option in
    let (>>=) = fun a b -> Option.bind a ~f:b in
    let (</>) = fun a b -> if Option.is_some a then a else b in
    let rec loop lines machines current_machine =
        match lines with
        | [] -> machines
        | hd :: lines -> begin
            let cs = String.to_list hd in
            let curr_input =
                begin
                    parse_literal "Button A: " cs >>= fun (_, cs) ->
                    parse_literal "X+" cs >>= fun (_, cs) ->
                    parse_number cs >>= fun (dx, cs) ->
                    parse_literal ", Y+" cs >>= fun (_, cs) ->
                    parse_number cs >>= fun (dy, _) ->
                    Some (Button (dx, dy))
                end
                </>
                begin
                    parse_literal "Button B: " cs >>= fun (_, cs) ->
                    parse_literal "X+" cs >>= fun (_, cs) ->
                    parse_number cs >>= fun (dx, cs) ->
                    parse_literal ", Y+" cs >>= fun (_, cs) ->
                    parse_number cs >>= fun (dy, _) ->
                    Some (Button (dx, dy))
                end
                </>
                begin
                    parse_literal "Prize: " cs >>= fun (_, cs) ->
                    parse_literal "X=" cs >>= fun (_, cs) ->
                    parse_number cs >>= fun (dx, cs) ->
                    parse_literal ", Y=" cs >>= fun (_, cs) ->
                    parse_number cs >>= fun (dy, _) ->
                    Some (Prize (dx, dy))
                end
                </>
                None
            in
            match curr_input with
            | None -> loop lines machines []
            | Some (Button c) -> loop lines machines (c :: current_machine)
            | Some (Prize c) -> 
                    let new_machine =
                        match current_machine with
                        | b2 :: b1 :: [] -> (b1, b2, c)
                        | _ -> raise (Invalid_argument "Machine too small")
                    in
                    loop lines (new_machine :: machines) []
        end
    in
    loop lines [] []

let dot_product (a0, a1) (b0, b1) = (a0*b0) + (a1*b1)
(* let ( <> ) = fun (a0, a1) (b0, b1) -> (a0 * b0) + (a1 * b1) *)

let solve_machine machine =
    let b1, b2, prize = machine in
    let ( /* ) = fun c (x0, x1) -> (c*x0, c*x1) in
    let ( |-| ) = fun (a0,a1) (b0,b1) -> (a0-b0,a1-b1) in
    let rec loop sols b1_presses =
        if b1_presses < 0 then
            (* let (b1_x, b1_y), (b2_x, b2_y), (p_x, p_y) = machine in *)
            (* Stdio.printf "(%d,%d) | (%d,%d) | (%d,%d)\n" b1_x b1_y b2_x b2_y p_x p_y; *)
            (* Advent.print_list ~pfun:(fun (x,y) -> Stdio.printf "(%d,%d)" x y) sols; *)
            (* Stdio.print_endline ""; *)
            sols
        else
            let remaining = prize |-| (b1_presses /* b1) in
            let rem_x, rem_y = remaining in
            let b2_x, b2_y = b2 in
            let b2_presses = rem_x / b2_x in
            if rem_y = b2_y * b2_presses && Int.between b2_presses ~low:0 ~high:100 then
                let () = if not(rem_x % b2_x = 0 && rem_y % b2_y = 0) then 
                    Stdio.print_endline "SHIT FUCK IT AL BROKE"
                in
                let sol = (b1_presses, b2_presses) in
                loop (sol :: sols) (b1_presses-1)
            else
                loop sols (b1_presses-1)
    in
    loop [] 100

let pt1_solution machines =
    machines
    |> List.map ~f:solve_machine
    |> List.map ~f:(List.map ~f:(dot_product (3,1)) )
    |> List.map ~f:(List.min_elt ~compare:(-))
    |> List.map ~f:(Option.value ~default:0)
    |> List.fold ~init:0 ~f:(+)


let solve () =
    let filename = "input/day13.txt" in
    (* let filename = "input/day13_test.txt" in *)
    let lines = Advent.read_lines filename in
    let machines = parse_problem lines in
    (* List.iter machines ~f:begin fun ((b1_x, b1_y),(b2_x, b2_y),(p_x, p_y)) -> *)
    (*     Stdio.printf "Button A: X+%d, Y+%d\n" b1_x b1_y; *)
    (*     Stdio.printf "Button B: X+%d, Y+%d\n" b2_x b2_y; *)
    (*     Stdio.printf "Prize: X=%d, Y=%d\n" p_x p_y; *)
    (*     Stdio.print_endline "" *)
    (* end; *)

    let sol = pt1_solution machines in
    Stdio.printf "The cost to win all the prizes is %d tokens\n" sol
