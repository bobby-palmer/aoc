open! Aoc
open! Core

module Cpu = struct
  module Instruction = struct
    type t =
      | Nop of int
      | Acc of int
      | Jmp of int

    let of_string_exn s =
      let i, num = String.lsplit2_exn s ~on:' ' in
      let num = Int.of_string num in
      match i with
      | "nop" -> Nop num
      | "acc" -> Acc num
      | "jmp" -> Jmp num
      | _ -> raise_s [%message "unexpected instruction string" (s : string)]
    ;;
  end

  type t =
    { acc : int
    ; pc : int
    }

  let init = { acc = 0; pc = 0 }

  let apply t = function
    | Instruction.Nop _ -> { t with pc = t.pc + 1 }
    | Acc num -> { pc = t.pc + 1; acc = t.acc + num }
    | Jmp num -> { t with pc = t.pc + num }
  ;;
end

let instructions =
  Input.get_exn ~year:2020 ~day:8
  |> String.split_lines
  |> List.map ~f:Cpu.Instruction.of_string_exn
  |> List.mapi ~f:(fun i instr -> i, instr)
  |> Int.Map.of_alist_exn
;;

let rec execute_until (cpu : Cpu.t) instructions =
  match Map.find instructions cpu.pc with
  | Some instruction ->
    execute_until (Cpu.apply cpu instruction) (Map.remove instructions cpu.pc)
  | None -> cpu
;;

let part1 =
  let cpu = execute_until Cpu.init instructions in
  cpu.acc
;;

let part2 =
  let out_of_bounds = Map.length instructions in
  Map.to_alist instructions
  |> List.filter_map ~f:(fun (key, instruction) ->
    let%map.Option new_instruction =
      let open Cpu.Instruction in
      match instruction with
      | Nop num -> Some (Jmp num)
      | Jmp num -> Some (Nop num)
      | _ -> None
    in
    Map.set instructions ~key ~data:new_instruction)
  |> List.map ~f:(execute_until Cpu.init)
  |> List.filter ~f:(fun cpu -> cpu.pc = out_of_bounds)
  |> List.map ~f:(fun cpu -> cpu.acc)
  |> List.hd_exn
;;

let () = print_s [%message "" (part1 : int) (part2 : int)]
