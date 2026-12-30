let sort_fields fields = 
  List.sort (fun (n1, _) (n2, _) -> Stdlib.compare n1 n2) fields
;;
