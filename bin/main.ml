let run_day day = 
    match day with
    (* | "01" -> Day01.solve() *)
    | "02" -> Day02.solve()
    | "03" -> Day03.solve()
    | "05" -> Day05.solve()
    | "06" -> Day06.solve()
    | "07" -> Day07.solve()
    | "08" -> Day08.solve()
    | "09" -> Day09.solve()
    | "10" -> Day10.solve()
    | "11" -> Day11.solve()
    | "12" -> Day12.solve()
    | "13" -> Day13.solve()
    | _ -> Printf.printf "Error: Day %s not implemented\n" day
;;

let () = 
    if Array.length Sys.argv < 2 then
        Printf.printf "Error: Please provide the day number"
    else
        let day = Sys.argv.(1) in
        run_day day
;;
