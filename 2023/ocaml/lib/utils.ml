open Base

let rec transpose_list_of_list (lss: 'a list list) : 'a list list =
  match lss with
  | [] | []::_ -> []
  | ls -> List.(
    map ~f:hd_exn ls :: transpose_list_of_list (map ~f:tl_exn ls)
  )

let split_list ls ~f =
  List.fold_left ls ~init:[] ~f:begin
    fun acc el -> 
      if f el then [[]]::acc
      else match acc with
      | [] -> [[el]] 
      | hd::tl -> (el::hd)::tl
  end
