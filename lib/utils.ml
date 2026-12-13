let sort_fields fields = 
  List.sort (fun (n1, _) (n2, _) -> Stdlib.compare n1 n2) fields
;;

let result_all lst =
  let rec aux acc = function
    | [] -> Ok (List.rev acc)
    | Ok x :: rest -> aux (x::acc) rest
    | Error e :: _ -> Error e
  in
  aux [] lst
;;

let result_map f lst =
  let rec aux acc = function
    | [] -> Ok (List.rev acc)
    | x :: rest ->
      (match f x with
      | Ok y -> aux (y :: acc) rest
      | Error e -> Error e)
  in
  aux [] lst
;;
