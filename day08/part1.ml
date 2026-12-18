let read_input c =
  let seed = Scanf.sscanf (input_line c) "Seed: %s" Fun.id in
  let start = Scanf.sscanf (input_line c) "Password start: %d" Fun.id in
  let length = Scanf.sscanf (input_line c) "Password length: %d" Fun.id in
  (seed, start, length)


type ('r, 'a) loop_case = Stop of 'r | Continue of 'a

let rec loop x f =
  match f x with
  | Stop r -> r
  | Continue y -> loop y f


let () =
  let (seed, start, length) =
    In_channel.with_open_text "input.txt" read_input in

  let b = Buffer.create length in
  Buffer.add_string b seed;

  loop 0 (fun i ->
    if Buffer.length b >= length + start then
      Stop ()
    else
      let s =
        Buffer.sub b i (i+1)
        |> String.to_seq
        |> List.of_seq
        |> List.rev
        |> List.to_seq
        |> String.of_seq in
      let () = Buffer.add_string b s in
      Continue (i+1));

  Buffer.sub b (start - 1) length
  |> Printf.printf "%s\n"
