open! Aoc
open! Core

module Parse = struct
  open Re

  let color = group (seq [ rep1 alpha; space; rep1 alpha ])
  let name = compile (seq [ bos; color; str " bags contain" ])
  let contained = compile (seq [ group (rep1 digit); space; color; space; str "bag" ])

  let parse line =
    let name = Group.get (exec name line) 1 in
    let contains =
      let%map.List group = all contained line in
      let count = Group.get group 1 |> Int.of_string in
      let color = Group.get group 2 in
      count, color
    in
    name, contains
  ;;
end

let bags =
  Input.get_exn ~year:2020 ~day:7 |> String.split_lines |> List.map ~f:Parse.parse
;;

let golden_bag = "shiny gold"

let part1 =
  let tbl = Hashtbl.create (module String) in
  let open String in
  let rec contains_golden bag =
    Hashtbl.find_or_add tbl bag ~default:(fun () ->
      let contained = List.Assoc.find_exn bags bag ~equal |> List.map ~f:snd in
      List.exists contained ~f:(equal golden_bag)
      || List.exists contained ~f:contains_golden)
  in
  List.count bags ~f:(fun (bag, _) -> contains_golden bag)
;;

let part2 =
  let tbl = Hashtbl.create (module String) in
  let open String in
  let rec count_contained bag =
    Hashtbl.find_or_add tbl bag ~default:(fun () ->
      let contained = List.Assoc.find_exn bags bag ~equal in
      List.map contained ~f:(fun (count, bag) -> count * (1 + count_contained bag))
      |> List.fold ~init:0 ~f:Int.( + ))
  in
  count_contained golden_bag
;;

let () = print_s [%message "" (part1 : int) (part2 : int)]
