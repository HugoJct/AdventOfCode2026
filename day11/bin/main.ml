type condition = 
        | Greater of int
        | Lesser of int;;

type operation =
        | Plus of int * (condition option)
        | Minus of int * (condition option);;

type interval = {
        low: int;
        high: int
}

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
        | "acc"::"="::"acc"::"+"::value::[] -> begin
                let value = (int_of_string value) in
                Plus(value, None)
        end
        | "acc"::"="::"acc"::"+"::value::"if"::"acc"::op::value2::[] -> begin
                let value = (int_of_string value) and
                value2 = (int_of_string value2) in 
                if op = "<" 
                then Plus(value, Some(Lesser(value2)))
                else Plus(value, Some(Greater(value2)))
        end
        | "acc"::"="::value::"-"::"acc"::[] -> begin
                let value = (int_of_string value) in
                Minus(value, None)
        end
        | "acc"::"="::value::"-"::"acc"::"if"::"acc"::op::value2::[]-> begin
                let value = (int_of_string value) and
                value2 = (int_of_string value2) in 
                if op = "<" 
                then Minus(value, Some(Lesser(value2)))
                else Minus(value, Some(Greater(value2)))
        end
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

let part1 instructions = (List.fold_left (fun acc x -> (apply_instruction x acc)) 2026 instructions);;

(* Mistral wrote this *)
(* =================== *)
let merge ivs =
        List.sort (fun a b -> compare a.low b.low) ivs
        |> List.fold_left (fun acc iv -> begin
                match acc with
                | prev::rest when iv.low <= prev.high + 1 -> ({ prev with high = max prev.high iv.high })::rest
                | _ -> (iv::acc)
        end) []
        |> List.rev;;

let intersection a b =
        let low = max a.low b.low and 
        high = min a.high b.high in
        if low <= high 
        then Some { low; high } 
        else None

let half_lines = function
        | Greater y -> { low = y + 1; high = max_int }, { low = min_int; high = y }
        | Lesser y  -> { low = min_int; high = y - 1 }, { low = y; high = max_int }
(* =================== *)

(* I also had a little help to debug this *)
let step instr intervals =
        match instr with
        | Plus (v, None) -> List.map (fun i -> begin 
                { 
                        low = i.low - v; 
                        high = i.high - v 
                }
        end) intervals
        | Minus (v, None) -> List.map (fun i -> begin 
                { 
                        low = v - i.high; 
                        high = v - i.low 
                }
        end) intervals
        | Plus (v, Some c) -> begin
                let h, outside = half_lines c in
                List.concat_map (fun i ->
                (match (intersection { low = i.low - v; high = i.high - v } h) with 
                        | Some x -> [x] 
                        | None -> []
                ) @ (
                match (intersection i outside) with 
                        |Some x -> [x] 
                        | None -> []
                )) intervals
                |> merge
        end
        | Minus (v, Some c) -> begin
                let h, outside = half_lines c in
                List.concat_map (fun i ->
                (
                match (intersection { low = v - i.high; high = v - i.low } h) with 
                        | Some x -> [x] 
                        | None -> []
                ) @ (
                match (intersection i outside) with 
                        | Some x -> [x] 
                        | None -> []
                )) intervals
                |> merge
        end

let part2 instructions =
  let rec aux ins intervals = match ins with
    | e::l -> aux l (step e intervals)
    | [] -> intervals in
  aux (List.rev instructions) [ { low = 2026; high = 2026 } ]
  |> List.fold_left (fun acc x -> acc + (x.high - x.low + 1)) 0

let () = 
        let lines = (parse_file "res/input.txt") in 
        let instructions = (List.map (fun x -> (parse_line x)) lines) in 
        print_int (part1 instructions); print_newline (); 
        print_int (part2 instructions); print_newline ();;

