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

let part1 grid = 
        for i = 0 to (List.length grid) - 1
        do
                for j = 0 to (List.length (List.nth grid i)) - 1
                do
                        print_char (List.nth (List.nth grid i) j) ; print_string " "
                done ; 
                print_newline ()
        done ;;


let () = 
        let grid = (List.map (fun x -> (List.of_seq (String.to_seq x))) (parse_file "res/two2.txt")) in 
        (* List.iter (fun x -> (List.iter (fun y -> print_char y ; print_string " ") x) ; print_newline ()) grid;  *)
        part1 grid;;

