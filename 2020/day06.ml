open! Aoc
open! Core

let groups =
  Input.get_exn ~year:2020 ~day:6 |> String.split_lines |> Util.group_by_empty_lines
;;

let part1 =
  let group_counts =
    let%map.List group = groups in
    let answers =
      List.concat_map group ~f:String.to_list |> List.dedup_and_sort ~compare:Char.compare
    in
    List.length answers
  in
  List.fold group_counts ~init:0 ~f:Int.( + )
;;

let part2 =
  List.map groups ~f:(fun group ->
    let set_of_answers = Fn.compose Char.Set.of_list String.to_list in
    List.map group ~f:set_of_answers
    |> List.reduce ~f:Set.inter
    |> Option.value_exn
    |> Set.length)
  |> List.fold ~init:0 ~f:Int.( + )
;;

let () = print_s [%message "" (part1 : int) (part2 : int)]
