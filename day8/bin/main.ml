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

let parse_data lines =
        let seed = ref "" and
        start = ref 0 and
        length = ref 0 in
        List.iter (fun x -> (
                match (String.split_on_char ' ' x) with
                        | "Seed:"::_seed::[] -> seed := _seed
                        | "Password"::"start:"::_start::[] ->  start := (int_of_string _start)
                        | "Password"::"length:"::_length::[] -> length := (int_of_string _length)
                        | _ -> failwith ("unknown input: "^x)
                )) lines; 
        (!seed, !start, !length);;

let reverse_string str = (String.of_seq (List.to_seq (List.rev (List.of_seq (String.to_seq str)))));;

let compute_pass seed start length = 
        let rec aux newseed rank = 
        (* print_endline newseed ;  *)
        if (String.length newseed) >= (start + length) 
        then (String.sub newseed (start-1) length)
        else (aux (newseed^(reverse_string (String.sub newseed (rank-1) rank))) (rank+1)) in 
        (aux seed 1);;

let () = 
        let (seed, start, length) = (parse_data (parse_file "res/input.txt")) in
        print_endline (compute_pass seed start length);;

