open! Aoc
open! Core

let nums =
  (* TODO make this a utility *)
  Input.get_exn ~year:2026 ~day:1 |> String.split_lines |> List.map ~f:Int.of_string
;;

let sorted_by_freq =
  List.sort_and_group nums ~compare
  |> List.sort ~compare:(Comparable.lift Int.compare ~f:List.length)
  |> List.map ~f:List.hd_exn (* All values in each list are the same *)
;;

let part1 = List.take (List.rev sorted_by_freq) 3 |> List.reduce_exn ~f:Int.( * )
let part2 = List.take sorted_by_freq 3 |> List.reduce_exn ~f:Int.( * )
let () = print_s [%message "" (part1 : int) (part2 : int)]
