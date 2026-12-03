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

(* For every instructions get the index of the first occurence          *)
(* in the string twice the size of the waypoints order to guarantee     *)
(* to have a valid index.                                               *)
(* Add that to the current position to get the answer                   *)
(* Compute modulo len to account for pos also being the counter         *)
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

(* Sort the instructions by attributing a weight to each        *)
(* The weight is the index of the preceding element in waypoint *)
(* list.                                                        *)
let sort_instructions waypoints instructions =
        List.sort (fun a b -> (
                let indexa = (String.index waypoints a) and
                indexb = (String.index waypoints b) in
                let indexa = if indexa - 1 < 0 then 5 else indexa - 1 and
                indexb = if indexb -1 < 0 then 5 else indexb - 1 in
                indexb - indexa 
        )) instructions;;

let () = 
        let waypoints = "roygbv" and 
        instructions = (List.of_seq (String.to_seq (List.hd (parse_file "res/input.txt")))) in
        (* List.iter (fun x -> print_char x ; print_string " ") instructions ; print_newline () ;  *)
        (* List.iter (fun x -> print_char x ; print_string " ") (sort_instructions waypoints instructions) ; print_newline () ;  *)
        print_int (part1 waypoints instructions); 
        print_string " " ;
        print_int (part1 waypoints (sort_instructions waypoints instructions));;

