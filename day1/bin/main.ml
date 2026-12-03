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
                    
let count_occs = 
        let lassoc = ref [] in 
        let lines = (parse_file "res/input.txt") in 
        List.iter (fun line -> 
                let x = match (List.assoc_opt (int_of_string line) !lassoc) with
                        | Some a -> a+1
                        | None -> 0 in
                lassoc := ((int_of_string line), x)::(List.remove_assoc (int_of_string line) !lassoc)) lines ; 
        !lassoc;;

let rec count_product_first_three ls product remaining  = 
if remaining = 0 
        then product 
        else (
                match (List.hd ls) with
                | (k, _) -> (count_product_first_three (List.tl ls) (product*k) (remaining-1))
);;

let count_most_common = 
        let lassoc = count_occs in 
        let sorted_assoc = List.sort (fun (_, v1) (_, v2) -> v2 - v1) lassoc in
        (count_product_first_three sorted_assoc 1 3);;

let count_least_common = 
        let lassoc = count_occs in 
        let sorted_assoc = List.rev(List.sort (fun (_, v1) (_, v2) -> v2 - v1) lassoc) in
        (count_product_first_three sorted_assoc 1 3);;

let () = 
        let mcom = count_most_common and 
        lcom = count_least_common in 
        print_int mcom ; print_string " " ; print_int lcom ; print_newline ();;
