open! Aoc
open! Core

let jolts =
  Input.get_exn ~year:2020 ~day:10 |> String.split_lines |> List.map ~f:Int.of_string
;;

let device_jolts =
  let max = List.max_elt jolts ~compare |> Option.value_exn in
  max + 3
;;

let part1 =
  let rec window = function
    | a :: b :: xs -> (a, b) :: window (b :: xs)
    | _ -> []
  in
  (* Including endpoints of device and wall outlet *)
  let jolts = 0 :: device_jolts :: jolts in
  let diffs =
    jolts |> List.sort ~compare |> window |> List.map ~f:(fun (low, high) -> high - low)
  in
  let ones = List.count diffs ~f:(equal 1) in
  let threes = List.count diffs ~f:(equal 3) in
  ones * threes
;;

let part2 =
  let jolts = 0 :: jolts in
  let can_connect from to_ =
    let diff = from - to_ in
    1 <= diff && diff <= 3
  in
  let tbl = Hashtbl.create (module Int) in
  let rec count_ways from =
    Hashtbl.find_or_add tbl from ~default:(fun () ->
      match from with
      | 0 -> 1
      | _ ->
        List.filter jolts ~f:(can_connect from)
        |> List.map ~f:count_ways
        |> List.fold ~init:0 ~f:Int.( + ))
  in
  count_ways device_jolts
;;

let () = print_s [%message "" (part1 : int) (part2 : int)]
