let range a b =
  Seq.init (b-a) (fun i -> i + a)


let read_input c =
  let seed = Scanf.sscanf (input_line c) "Seed: %s" Fun.id in
  let start = Scanf.sscanf (input_line c) "Password start: %d" Fun.id in
  let length = Scanf.sscanf (input_line c) "Password length: %d" Fun.id in
  (seed, start + 100_000_000_000_000, length)


let isqrt n =
  float_of_int n |> sqrt |> int_of_float


let inverse_triangular_number n =
  (isqrt (8*n + 1) - 1) / 2


let rec char_at seed position =
  if position < String.length seed then
    String.get seed position
  else
    let s = position - String.length seed in
    let row = inverse_triangular_number s in
    let remainder = (row+1)*(row+2)/2 - s - 1 in
    char_at seed (row + remainder)


let () =
  let (seed, start, length) =
    In_channel.with_open_text "input.txt" read_input in

  range (start - 1) (start - 1 + length)
  |> Seq.map (char_at seed)
  |> String.of_seq
  |> Printf.printf "%s\n"
