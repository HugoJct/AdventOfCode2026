type offset = string * int * int;;

type point =
        | Point of string * int * int
        | Offset of string * offset
        | Between of string * string * string;;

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

let parse_coords str = 
        match (String.split_on_char ',' str) with
        | l::r::[] -> ((int_of_string l), (int_of_string r))
        | _ -> failwith "wrong format"

let parse_line line =
        match (String.split_on_char ' ' line) with
        | point::"is"::"at"::coords::[] -> (
                        let coords = (parse_coords coords) in Point(point, (fst coords), (snd coords))
        )
        | point::"is"::offset::"from"::otherpoint::[] -> (
                        let coords = (parse_coords offset) in Offset(point, (otherpoint, (fst coords), (snd coords)))
        )
        | point::"is"::"between"::first::"and"::second::[] -> Between(point, first, second)
        | _ -> failwith "error parse_line";;

let find_point pointname points = 
        try 
        (List.find (fun p -> 
        match p with
        | Point(name, _, _) -> name = pointname
        | Offset(name, _) -> name = pointname
        | Between(name, _, _) -> name = pointname
        )) points
        with Not_found -> failwith ("not found "^pointname);;

let rec get_point_coords pointname points =
        match (find_point pointname points) with
        | Point(_, a, b) -> (a, b)
        | Offset(_, (name2, a, b)) -> (
                let coords = (get_point_coords name2 points) in
                (((fst coords) + a), ((snd coords) + b)) 
                )
        | Between(_, l, r) -> (
                        let coordsa = (get_point_coords l points) and 
                        coordsb = (get_point_coords r points) in
                        ( (((fst coordsa) + (fst coordsb)) / 2),  (((snd coordsa) + (snd coordsb)) / 2))
        );;

let part1 points = 
        let coords = (get_point_coords "SHOVEL" points) in 
        (string_of_int (fst coords))^","^(string_of_int (snd coords));;

let () = 
        let points  = List.map (fun l -> parse_line l) (parse_file "res/input.txt") in
        (* List.iter (fun x -> ( *)
        (* match x with *)
        (* | Point(name, a, b) -> print_endline (name^" @ "^(string_of_int a)^" "^(string_of_int b)) *)
        (* | Offset(name, (name2, a, b)) -> print_endline (name^" @ "^name2^" "^(string_of_int a)^" "^(string_of_int b)) *)
        (* | Between(name, l, r) -> print_endline (name^" @ ("^l^" - "^r^")") *)
        (* )) points;  *)
        print_endline (part1 points);;


