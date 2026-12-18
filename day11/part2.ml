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


let empty_interval = (1, 0)


let intersection (l1, r1) (l2, r2) =
  (max l1 l2, min r1 r2)


let union (l1, r1) (l2, r2) =
  if l1 > r1 && l2 > r2 then
    []
  else if l1 > r1 then
    [l2, r2]
  else if l2 > r2 then
    [l1, r1]
  else if r1+1 < l2 || r2+1 < l1 then
    [l1, r1; l2, r2]
  else
    [min l1 l2, max r1 r2]


let condition_interval (condition_opt: condition option): int * int =
  match condition_opt with
  | None -> (Int.min_int, Int.max_int)
  | Some condition -> 
    match (condition.left, condition.comparison, condition.right) with
    | (Acc, Less, Constant n) | (Constant n, Greater, Acc) ->
      (Int.min_int, n-1)
    | (Acc, Greater, Constant n) | (Constant n, Less, Acc) ->
      (n+1, Int.max_int)
    | _ -> assert false


let negated_condition_interval (condition_opt: condition option): int * int =
  match condition_opt with
  | None -> empty_interval
  | Some condition ->
    match (condition.left, condition.comparison, condition.right) with
    | (Acc, Less, Constant n) | (Constant n, Greater, Acc) ->
        (n, Int.max_int)
    | (Acc, Greater, Constant n) | (Constant n, Less, Acc) ->
        (Int.min_int, n)
    | _ -> assert false


let sort2 (a, b) = (min a b, max a b)


let unrun_instruction (instruction: instruction)
                      (intervals: (int * int) list): (int * int) list =
  let unoperate acc =
    match (instruction.left, instruction.operation, instruction.right) with
    | (Acc, Add, Constant n) -> acc - n
    | (Acc, Sub, Constant n) -> acc + n
    | (Constant n, Add, Acc) -> acc - n
    | (Constant n, Sub, Acc) -> n - acc
    | _ -> assert false in
  intervals |> List.concat_map (fun (l, r) ->
    let (lt, rt) = condition_interval instruction.condition in
    let (l1, r1) = intersection (lt, rt) (sort2 (unoperate l, unoperate r)) in
    let (lf, rf) = negated_condition_interval instruction.condition in
    let (l2, r2) = intersection (lf, rf) (l, r) in
    union (l1, r1) (l2, r2))


let () =
  let input = In_channel.with_open_text "input.txt" read_input in
  let instructions = List.map parse_line input in

  List.fold_right unrun_instruction instructions [2026, 2026]
  |> List.map (fun (l, r) -> r - l + 1)
  |> List.fold_left (+) 0
  |> Printf.printf "%d\n"
