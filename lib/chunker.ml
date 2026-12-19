type params = { min_size : int; target_size : int; max_size : int }

let params_for_max_file_bytes max_file_bytes =
  if max_file_bytes < 5 then invalid_arg "max_file_bytes is too small";
  let min_size = max_file_bytes / 5 in
  let target_size = max_file_bytes * 3 / 5 in
  let max_size = max_file_bytes * 4 / 5 in
  { min_size; target_size; max_size }

let default_params = params_for_max_file_bytes (20 * 1024 * 1024)

let gear_table =
  let seed = ref 0x9e3779b97f4a7c15L in
  let next () =
    seed := Int64.add !seed 0x9e3779b97f4a7c15L;
    let z = !seed in
    let z =
      Int64.mul
        (Int64.logxor z (Int64.shift_right_logical z 30))
        0xbf58476d1ce4e5b9L
    in
    let z =
      Int64.mul
        (Int64.logxor z (Int64.shift_right_logical z 27))
        0x94d049bb133111ebL
    in
    Int64.logxor z (Int64.shift_right_logical z 31)
  in
  Array.init 256 (fun _ -> next ())

let bits_for_space space =
  let rec loop bits value =
    if value >= space || bits >= 62 then bits
    else loop (bits + 1) (Int64.shift_left value 1)
  in
  loop 0 1L

let mask_for_params params =
  let space = max 1 (params.target_size - params.min_size) in
  let bits = bits_for_space (Int64.of_int space) in
  if bits <= 0 then 0L else Int64.sub (Int64.shift_left 1L bits) 1L

let chunk ?(params = default_params) data =
  let len = String.length data in
  if len = 0 then []
  else
    let mask = mask_for_params params in
    let boundary hash = Int64.logand hash mask = 0L in
    let rec scan start limit =
      let h = ref 0L in
      let i = ref start in
      let stop = ref false in
      let boundary_pos = ref None in
      while (not !stop) && !i < limit do
        let c = Char.code (String.unsafe_get data !i) in
        h := Int64.add (Int64.shift_left !h 1) (Array.unsafe_get gear_table c);
        incr i;
        let chunk_len = !i - start in
        if chunk_len >= params.min_size && boundary !h then begin
          boundary_pos := Some !i;
          stop := true
        end
      done;
      ignore !h;
      match !boundary_pos with Some p -> p | None -> !i
    in
    let rec loop pos acc =
      if pos >= len then List.rev acc
      else
        let remaining = len - pos in
        let end_pos =
          if remaining <= params.min_size then len
          else
            let limit = min len (pos + params.max_size) in
            scan pos limit
        in
        let piece = String.sub data pos (end_pos - pos) in
        loop end_pos (piece :: acc)
    in
    loop 0 []
