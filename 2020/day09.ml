open! Aoc
open! Core

let nums =
  Input.get_exn ~year:2020 ~day:9 |> String.split_lines |> List.map ~f:Int.of_string
;;

let preamble_length = 25

let two_sum lst ~target =
  Sequence.of_list lst
  |> Sequence.folding_map ~init:Int.Set.empty ~f:(fun seen num ->
    Set.add seen num, Set.mem seen (target - num))
  |> Sequence.exists ~f:Fn.id
;;

(* Pop front and push to back *)
let qdq lst elt = List.tl_exn lst @ [ elt ]

let part1 =
  let preamble, rest = List.split_n nums preamble_length in
  let is_valid =
    List.folding_map rest ~init:preamble ~f:(fun preamble num ->
      qdq preamble num, not (two_sum ~target:num preamble))
  in
  List.zip_exn rest is_valid |> List.find_exn ~f:snd |> fst
;;

let part2 =
  let prefix_sum =
    0 :: List.folding_map nums ~init:0 ~f:(fun acc num -> acc + num, acc + num)
  in
  let target = part1 in
  let start, end_ =
    List.filter_mapi prefix_sum ~f:(fun start_of_range sum ->
      let looking_for = target + sum in
      let%map.Option end_of_range, _ =
        List.findi prefix_sum ~f:(fun _ sum -> sum = looking_for)
      in
      start_of_range, end_of_range)
    |> List.hd_exn
  in
  let range = List.sub nums ~pos:start ~len:(end_ - start) in
  let min = List.min_elt range ~compare |> Option.value_exn in
  let max = List.max_elt range ~compare |> Option.value_exn in
  min + max
;;

let () = print_s [%message "" (part1 : int) (part2 : int)]
