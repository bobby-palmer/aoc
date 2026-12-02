open! Aoc
open! Core

module Color = struct
  type t =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet
  [@@deriving enumerate, compare, equal]

  let of_char = function
    | 'r' -> Red
    | 'o' -> Orange
    | 'y' -> Yellow
    | 'g' -> Green
    | 'b' -> Blue
    | 'v' -> Violet
    | color -> raise_s [%message "invalid color" (color : char)]
  ;;

  (* Could use match for performance here... *)
  let index color =
    List.findi_exn all ~f:(fun _ this_color -> equal color this_color) |> fst
  ;;

  let distance a b =
    let a = index a in
    let b = index b in
    let diff = b - a in
    match diff <= 0 with
    | true -> diff + List.length all
    | false -> diff
  ;;
end

let instructions =
  Input.get_exn ~year:2026 ~day:2
  |> String.strip
  |> String.to_list
  |> List.map ~f:Color.of_char
;;

let part1 =
  List.fold instructions ~init:(0, Color.Red) ~f:(fun (position, color) next_color ->
    position + Color.distance color next_color, next_color)
  |> fst
;;

let part2 =
  List.sort instructions ~compare:(Comparable.lift Int.compare ~f:(Color.distance Red))
  |> List.rev
  |> List.fold ~init:(0, Color.Red) ~f:(fun (position, color) next_color ->
    position + Color.distance color next_color, next_color)
  |> fst
;;

(* Maybe add constructors for easy testing with mocked inputs? *)
let () = print_s [%message "" (part1 : int) (part2 : int)]
