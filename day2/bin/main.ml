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

let part1 (waypoints : string) (instructions : char list) = 
        let len = (String.length waypoints) in 
        let rec aux pos (instr : char list) = 
                (
                match instr with
                | e::l -> (
                        let index = (String.index_from (waypoints^waypoints) ((pos mod len)+1) e) in  
                        aux (pos + (index-(pos mod len))) l
                        )
                | [] -> pos
                ) in
        aux 0 instructions;;

let () = 
        let waypoints = "roygbv" and 
        instructions = (List.of_seq (String.to_seq (List.hd (parse_file "res/input.txt")))) in
        (* List.iter (fun x -> print_char x ; print_string " ") instructions ; print_newline () ;  *)
        print_int (part1 waypoints instructions);;
