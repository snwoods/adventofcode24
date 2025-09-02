let sum_distances lst1 lst2 =
        let sorted_lst1 = List.sort compare lst1 in
        let sorted_lst2 = List.sort compare lst2 in
        List.fold_left2 (fun acc a b ->
                acc + abs (a - b)
        ) 0 sorted_lst1 sorted_lst2

let calc_distances filename =
        let ic = open_in filename in
        let a = ref [] in
        let b = ref [] in
        (try
                while true; do
                        (* Ignore the extra 2 spaces *)
                        let split_line = String.split_on_char ' ' (input_line ic) in
                        a := (int_of_string (List.nth split_line 0)) :: !a;
                        b := (int_of_string (List.nth split_line 3)) :: !b
                done
        with End_of_file ->
                close_in ic;);
        sum_distances !a !b
