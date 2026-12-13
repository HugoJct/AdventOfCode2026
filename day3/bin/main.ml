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
        for i = (x+1) to (Array.length grid) - 1
        do
                try 
                        let offset = i - x in 
                        if grid.(i).(y) = '#' && (*top right*)
                                grid.(i).(y+offset) = '#' && (*bottom left*)
                                grid.(x).(y+offset) = '#' (*bottom right*)
                        then ret := !ret + 1
                with Invalid_argument(_) -> ret := !ret
        done ;
        !ret;;

let part1 grid = 
        let count = ref 0 in
        for i = 0 to (Array.length grid) - 1
        do
                for j = 0 to (Array.length grid.(i)) - 1
                do
                        (* print_char grid.(i).(j) ; print_string " ";  *)
                        if grid.(i).(j) = '#'
                        then count := !count + (check_square (i, j) grid)
                done ; 
                (* print_newline () *)
        done ;
        !count;;

let get_coords grid = 
        let coords = ref [] in
        for i = 0 to (Array.length grid) - 1
        do
                for j = 0 to (Array.length grid.(i)) - 1
                do
                        if grid.(i).(j) = '#'
                        then coords := (i,j)::!coords
                done ; 
        done ;
        (List.rev !coords);;

(* Teste si deux arbres, pris comme coins opposes (diagonale d'un carre),
   forment bien un carre dont les deux autres coins sont aussi des arbres.
   Convention : row = indice de ligne, col = indice de colonne. *)
let check_square2 (x, y) (x2, y2) grid =
        let nb_rows = Array.length grid in
        let nb_cols = Array.length grid.(0) in

        (* Le carre, s'il existe, a pour centre le milieu de la diagonale.
        On garde tout sous forme de SOMMES (et non de milieux) pour rester
        sur des entiers tant qu'on n'a pas verifie la parite. *)
        let sum_rows = x + x2 in        (* 2 * ligne du centre *)
        let sum_cols = y + y2 in        (* 2 * colonne du centre *)
        let offsetx = x2 - x in      (* diagonale, composante verticale *)
        let offsety = y2 - y in      (* diagonale, composante horizontale *)

        (* Les coins manquants sont le centre, decale d'un quart de tour
        de la demi-diagonale. Un quart de tour de (dr, dc) donne (dc, -dr),
        d'ou ces formules, encore multipliees par 2. *)
        let double_corner3_row = sum_rows - offsety in
        let double_corner3_col = sum_cols + offsetx in
        let double_corner4_row = sum_rows + offsety in
        let double_corner4_col = sum_cols - offsetx in

        (* Si les coordonnees doublees sont impaires, les vrais coins tomberaient
        sur des demi-positions : aucun carre a coins entiers possible. *)
        if double_corner3_row mod 2 <> 0 || double_corner3_col mod 2 <> 0
        then false
        else 
        begin
                let corner3 = (double_corner3_row / 2, double_corner3_col / 2) in
                let corner4 = (double_corner4_row / 2, double_corner4_col / 2) in
                let is_inside_grid (row, col) =
                        row >= 0 && row < nb_rows && col >= 0 && col < nb_cols and
                is_a_tree (row, col) = grid.(row).(col) = '#' in

                if not (is_inside_grid corner3 && is_inside_grid corner4) 
                then false
                else is_a_tree corner3 && is_a_tree corner4
        end

let part2 grid = 
        let count = ref 0 in 
        let coords = (get_coords grid) in 
        (* (List.iter (fun (a,b) -> (print_string ((string_of_int a)^" "^(string_of_int b))) ; print_newline()) coords) ; *)
        for i = 0 to (List.length coords) - 1
        do
                for j = i+1 to (List.length coords) - 1
                do
                        if (check_square2 (List.nth coords i) (List.nth coords j) grid)
                        then count := !count + 1
                done ; 
        done ;
        ( !count / 2 );;

let () = 
        let grid = (List.map (fun x -> x |> String.to_seq |> Array.of_seq) (parse_file "res/input.txt")) |> Array.of_list in 
        print_int (part1 grid); print_newline (); 
        print_int (part2 grid) ; print_newline ();;

