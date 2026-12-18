let rec read_input c =
  match input_line c with
  | exception End_of_file -> []
  | line -> line :: read_input c


type expression =
  | Acc
  | Constant of int


type operation = Add | Sub


type comparison = Less | Greater


type condition = {
  left: expression;
  comparison: comparison;
  right: expression;
}


type instruction = {
  left: expression;
  operation: operation;
  right: expression;
  condition: condition option;
}


let parse_expression = function
  | "acc" -> Acc
  | s -> Constant (int_of_string s)


let parse_operation = function
  | '+' -> Add
  | '-' -> Sub
  | _ -> assert false


let parse_comparison: char -> comparison = function
  | '<' -> Less
  | '>' -> Greater
  | _ -> assert false


let parse_condition s = Scanf.sscanf_opt s "if %s %c %s" @@
  fun left comparison right -> {
    left = parse_expression left;
    comparison = parse_comparison comparison;
    right = parse_expression right;
  }


let parse_line line = Scanf.sscanf line "acc = %s %c %s %s@$" @@
  fun left operation right rest -> {
    left = parse_expression left;
    operation = parse_operation operation;
    right = parse_expression right;
    condition = parse_condition rest;
  }


let evaluate_expression acc = function
  | Acc -> acc
  | Constant n -> n


let evaluate_comparison = function
  | Less -> (<)
  | Greater -> (>)


let evaluate_condition (acc: int) (condition_opt: condition option): bool =
  match condition_opt with
  | None -> true
  | Some condition ->
    let left = evaluate_expression acc condition.left in
    let comparison = evaluate_comparison condition.comparison in
    let right = evaluate_expression acc condition.right in
    comparison left right


let evaluate_operation = function
  | Add -> (+)
  | Sub -> (-)


let run_instruction (acc: int) (instruction: instruction): int =
  if evaluate_condition acc instruction.condition then
    let left = evaluate_expression acc instruction.left in
    let operation = evaluate_operation instruction.operation in
    let right = evaluate_expression acc instruction.right in
    operation left right
  else acc


let () =
  let input = In_channel.with_open_text "input.txt" read_input in
  let instructions = List.map parse_line input in

  List.fold_left run_instruction 2026 instructions
  |> Printf.printf "%d\n"
