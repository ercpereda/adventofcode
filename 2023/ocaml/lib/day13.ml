open Base
(* open Advent__Utils *)

module Mirrors = struct
  type t = char list list

  let of_string_list lst: t = lst
    |> List.map ~f:String.to_list

  let find_horizontal_refl mirrows =
    let rec _find_hrz_refl m1 m2 i =
      match m1, m2 with
      | hd::tl, [] -> _find_hrz_refl tl [hd] (i+1)
      | [], _ -> None
      | hd1::tl1, hd2::tl2 -> if List.compare Char.compare hd1 hd2 <> 0 then _find_hrz_refl tl1 (hd1::hd2::tl2) (i+1)
                              else if is_full_refl tl1 tl2 then Some i else _find_hrz_refl tl1 (hd1::hd2::tl2) (i+1)
    and is_full_refl m1 m2 =
      match m1, m2 with
      | _, [] | [], _ -> true
      | hd1::tl1, hd2::tl2 -> if List.compare Char.compare hd1 hd2 <> 0 then false 
                              else is_full_refl tl1 tl2
    in
    _find_hrz_refl mirrows [] 0

  (* let find_vertical_refl mirrows = mirrows *)
  (*   |> transpose_list_of_list *)
  (*   |> find_horizontal_refl *)
end

let part1_answer _input =
  "Not implemented"
  |> Stdio.print_endline

let part2_answer _input =
  "Not implemented"
  |> Stdio.print_endline
