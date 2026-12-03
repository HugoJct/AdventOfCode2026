(* creates a list of lines for the file *)
let parse_file filepath = 
        let file = open_in filepath in 
        let tryread () = 
                try 
                        Some (input_line file)
                with 
                        End_of_file -> None in
        let rec get_lines acc = 
                match tryread () with
                        | Some a -> get_lines (a::acc)
                        | None -> close_in file ; List.rev acc in
        get_lines [];;

(* Checks for a square towards the bottom right of the grid *)
(* It is known that (x, y) is a '#' *)
let check_square (x, y) grid = 
        let ret = ref 0 in
        for i = (x+1) to (List.length grid) - 1
        do
                try 
                        let offset = i - x in 
                        if (List.nth (List.nth grid i) y) = '#' && (*top right*)
                                (List.nth (List.nth grid (i)) (y+offset)) = '#' && (*bottom left*)
                                (List.nth (List.nth grid (x)) (y+offset)) = '#' (*bottom right*)
                        then ret := !ret + 1
                with Failure(_) -> ret := !ret
        done ;
        !ret;;

let part1 grid = 
        let count = ref 0 in
        for i = 0 to (List.length grid) - 1
        do
                for j = 0 to (List.length (List.nth grid i)) - 1
                do
                        (* print_char (List.nth (List.nth grid i) j) ; print_string " ";  *)
                        if (List.nth (List.nth grid i) j) = '#'
                        then count := !count + (check_square (i, j) grid)
                done ; 
                (* print_newline () *)
        done ;
        !count;;

let () = 
        let grid = (List.map (fun x -> (List.of_seq (String.to_seq x))) (parse_file "res/input.txt")) in 
        print_int (part1 grid); print_newline ();;

