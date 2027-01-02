let sort_fields fields = 
  List.sort (fun (n1, _) (n2, _) -> Stdlib.compare n1 n2) fields
;;

let field_duplicates lst =
  let seen = Hashtbl.create (List.length lst) in
  let dups = Hashtbl.create 16 in
  List.iter
    (fun (name, _) ->
      if Hashtbl.mem seen name then Hashtbl.replace dups name ()
      else Hashtbl.replace seen name ())
    lst;
  Hashtbl.to_seq_keys dups |> List.of_seq
;;
