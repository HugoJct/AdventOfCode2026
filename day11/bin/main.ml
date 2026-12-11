type condition = 
        | Greater of int
        | Lesser of int;;

type operation =
        | Plus of int * (condition option)
        | Minus of int * (condition option);;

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

let parse_line line = 
        match (String.split_on_char ' ' line) with
        | "acc"::"="::"acc"::"+"::value::[] -> (
                let value = (int_of_string value) in
                Plus(value, None)
        )
        | "acc"::"="::"acc"::"+"::value::"if"::"acc"::op::value2::[] -> (
                let value = (int_of_string value) and
                value2 = (int_of_string value2) in 
                if op = "<" 
                then Plus(value, Some(Lesser(value2)))
                else Plus(value, Some(Greater(value2)))
        )
        | "acc"::"="::value::"-"::"acc"::[] -> (
                let value = (int_of_string value) in
                Minus(value, None)
        )
        | "acc"::"="::value::"-"::"acc"::"if"::"acc"::op::value2::[]-> (
                let value = (int_of_string value) and
                value2 = (int_of_string value2) in 
                if op = "<" 
                then Minus(value, Some(Lesser(value2)))
                else Minus(value, Some(Greater(value2)))
        )
        | _ -> failwith "unknown string";;

let eval_cond cond acc = 
        match cond with 
        | Some(op) -> (
                match op with
                | Greater(comp) -> acc > comp 
                | Lesser(comp) -> acc < comp
        )
        | None -> true

let apply_instruction instr acc = 
        match instr with 
        | Plus(value, cond) -> (
                if (eval_cond cond acc) 
                then value + acc 
                else acc
        )
        | Minus(value, cond) -> (
                if (eval_cond cond acc) 
                then value - acc 
                else acc
        );;

let part1 lines = (List.fold_left (fun acc x -> (apply_instruction (parse_line x) acc)) 2026 lines);;

let () = 
        let lines = (parse_file "res/input.txt") in 
        print_int (part1 lines); print_newline ();;

