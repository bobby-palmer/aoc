open! Aoc
open! Core

module State = struct
  type t =
    | Floor
    | Empty
    | Occupied
  [@@deriving compare, equal]

  let of_char = function
    | '.' -> Floor
    | 'L' -> Empty
    | '#' -> Occupied
    | letter -> raise_s [%message "invalid grid letter" (letter : char)]
  ;;

  let is_seat t = equal t Empty || equal t Occupied
end

let grid =
  Input.get_exn ~year:2020 ~day:11
  |> Grid.of_string
  |> Grid.to_list
  |> List.Assoc.map ~f:State.of_char
  |> Map.of_alist_exn (module Point_2d)
;;

let count_occupied_neighbors ~grid point =
  Point_2d.extended_neighbors point
  |> List.map ~f:(Map.find grid)
  |> List.count ~f:(Option.exists ~f:(State.equal Occupied))
;;

let compute_next ~grid ~key ~data =
  let occupied_neighbors = count_occupied_neighbors ~grid key in
  match data with
  | State.Empty when occupied_neighbors = 0 -> State.Occupied
  | Occupied when occupied_neighbors >= 4 -> Empty
  | _ -> data
;;

let part1 =
  let rec iter_until_stop grid =
    let next = Map.mapi grid ~f:(compute_next ~grid) in
    match Map.equal State.equal grid next with
    | true -> next
    | false -> iter_until_stop next
  in
  iter_until_stop grid |> Map.count ~f:(State.equal Occupied)
;;

let _part2 = "todo"
let () = print_s [%message "" (part1 : int)]
