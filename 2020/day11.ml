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

let rec iter_until_stop grid compute_next =
  let next = Map.mapi grid ~f:(compute_next ~grid) in
  match Map.equal State.equal grid next with
  | true -> next
  | false -> iter_until_stop next compute_next
;;

let part1 = iter_until_stop grid compute_next |> Map.count ~f:(State.equal Occupied)

let rec lst_pairs = function
  | a :: b :: xs -> (a, b) :: lst_pairs (b :: xs)
  | _ -> []
;;

let neighbors =
  let seats = Map.filter grid ~f:State.is_seat |> Map.keys in
  let compare_row = Comparable.lift Int.compare ~f:Point_2d.row in
  let compare_col = Comparable.lift Int.compare ~f:Point_2d.col in
  let compare_diag_down =
    Comparable.lift Int.compare ~f:(fun p -> Point_2d.row p - Point_2d.col p)
  in
  let compare_diag_up =
    Comparable.lift Int.compare ~f:(fun p -> Point_2d.row p + Point_2d.col p)
  in
  let neighbors_in_group group_by sort_by =
    let groups =
      List.sort_and_group seats ~compare:group_by
      |> List.map ~f:(List.sort ~compare:sort_by)
    in
    let forward = List.concat_map groups ~f:lst_pairs in
    let backwards = List.concat_map groups ~f:(Fn.compose lst_pairs List.rev) in
    List.append forward backwards
  in
  List.concat_map
    [ compare_row, compare_col
    ; compare_col, compare_row
    ; compare_diag_down, compare_diag_up
    ; compare_diag_up, compare_diag_down
    ]
    ~f:(fun (group_by, sort_by) -> neighbors_in_group group_by sort_by)
  |> Map.of_alist_fold (module Point_2d) ~init:[] ~f:(fun lst elt -> elt :: lst)
;;

let count_occupied_neighbors ~grid point =
  let neighbors = Map.find neighbors point |> Option.value ~default:[] in
  List.map neighbors ~f:(Map.find_exn grid) |> List.count ~f:(State.equal Occupied)
;;

let compute_next ~grid ~key ~data =
  let occupied_neighbors = count_occupied_neighbors ~grid key in
  match data with
  | State.Empty when occupied_neighbors = 0 -> State.Occupied
  | Occupied when occupied_neighbors >= 5 -> Empty
  | _ -> data
;;

let part2 = iter_until_stop grid compute_next |> Map.count ~f:(State.equal Occupied)
let () = print_s [%message "" (part1 : int) (part2 : int)]
