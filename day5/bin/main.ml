type operation =
        | Append of int
        | Multiply of int
        | Divide of int
        | Replace of char * char 
        | ToOctal
        | Backspace;;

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
        get_lines [];; let parse_line line =
        let rec aux ls acc =
        match ls with 
        | '['::n::']'::l -> (aux l (Append(int_of_string (String.make 1 n))::acc))
                | '['::'*'::n::']'::l -> (aux l (Multiply (int_of_string (String.make 1 n))::acc))
                | '['::'/'::n::']'::l -> (aux l (Divide (int_of_string (String.make 1 n))::acc))
        | '['::a::'-'::'>'::b::']'::l -> (aux l (Replace (a, b)::acc))
                | '['::'o'::'c'::'t'::']'::l-> (aux l (ToOctal::acc))
                | '['::'b'::'k'::'s'::'p'::']'::l-> (aux l (Backspace::acc))
        | ' '::l -> (aux l acc)
        | [] -> (List.rev acc)
        | _ -> [] in 
        aux (List.of_seq (String.to_seq line)) [];;

let replace str a b =
        let rec aux ls replaced = (
        match ls with
                | c::l -> (
                        if c = a 
                        then  (aux l (b::replaced))
                        else  (aux l (c::replaced))
                )
                | [] -> (String.of_seq (List.to_seq (List.rev replaced)))
        ) in aux (List.of_seq (String.to_seq str)) [];;

let to_oct value =
  let rec aux v acc =
    if v = 0 then acc
    else aux (v / 8) (char_of_int (48 + v mod 8) :: acc)
  in
  if value = 0 then 0
  else int_of_string (String.of_seq (List.to_seq (aux value []))) ;;

let rec apply instructions value =
        match instructions with
        | Append(x)::l -> (apply l (int_of_string ((string_of_int value)^(string_of_int x)) ))
        | Multiply(x)::l -> (apply l (value * x))
        | Divide(x)::l -> (apply l (value / x))
        | Replace(a, b)::l -> (apply l (int_of_string (replace (string_of_int value) a b)))
        | ToOctal::l -> (apply l (to_oct value))
        | Backspace::l -> (
                        if (String.length (string_of_int value)) > 1 
                        then (apply l (int_of_string (String.sub (string_of_int value) 0 ((String.length (string_of_int value)) -1)) ))
                        else 0
                )
        | [] -> value

let part1 instructions = 
        let values = ref [] in 
        let rec aux counter instrs =
        if counter = 3 
        then (
                let new_val = (apply (List.rev instrs) 0) in 
                if not (List.exists (fun x -> x = new_val) !values)
                then values := (new_val::(!values))
        )
        else (List.iter (fun v ->(
                        aux (counter + 1) (v::instrs)
                        )) instructions) in 
        (aux 0 []) ;
        (* List.iter (fun x -> print_int x ; print_string " ") !values; *)
        List.fold_left (fun acc x -> acc + x) 0 !values;;

let part2 instructions = 
        let values = ref [] in 
        let rec aux value instr =
                let new_val = (apply (instr::[]) value) in 
                if (String.length (string_of_int new_val)) <= 4 && not (List.exists (fun x -> x = new_val) !values)
                then (
                        values := (new_val::(!values)) ; 
                        (* print_int new_val ; print_newline () ; *)
                        (List.iter (fun v -> (aux new_val v) ) instructions) 
                ) 
                (* else (print_string "too big " ; print_int new_val ; print_newline ()) *)
        in 
        (List.iter (fun v -> (aux 0 v) ) instructions) ; 
        List.fold_left (fun acc x -> acc + x) 0 !values;;

let () = 
        let instructions = (parse_line (List.hd (parse_file "res/input.txt"))) in
        print_int (part1 instructions); print_newline (); 
        print_int (part2 instructions); print_newline ();;

