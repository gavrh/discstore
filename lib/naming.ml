type kind = Chunk | Pack | Manifest

type t = {
  kind : kind;
  hash : string;
  sequence : int;
  codec : string;
  flags : int;
}

let kind_of_string = function
  | "c" -> Some Chunk
  | "p" -> Some Pack
  | "m" -> Some Manifest
  | _ -> None

let string_of_kind = function Chunk -> "c" | Pack -> "p" | Manifest -> "m"

let is_hex_char c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let is_hash s = String.length s = 64 && String.for_all is_hex_char s

let encode t =
  if not (is_hash t.hash) then
    invalid_arg "filename hash must be 64 hex characters";
  Printf.sprintf "ds1-%s-%s-%d-%s-%d.blob" (string_of_kind t.kind) t.hash
    t.sequence t.codec t.flags

let strip_suffix suffix s =
  let sl = String.length suffix in
  let len = String.length s in
  if len >= sl && String.sub s (len - sl) sl = suffix then
    Some (String.sub s 0 (len - sl))
  else None

let decode name =
  match strip_suffix ".blob" name with
  | None -> None
  | Some base -> (
      match String.split_on_char '-' base with
      | [ version; kind; hash; seq; codec; flags ] -> (
          if version <> "ds1" || not (is_hash hash) then None
          else
            match
              ( kind_of_string kind,
                int_of_string_opt seq,
                int_of_string_opt flags )
            with
            | Some kind, Some sequence, Some flags
              when sequence >= 0 && flags >= 0 && String.length codec = 1 ->
                Some { kind; hash; sequence; codec; flags }
            | _ -> None)
      | _ -> None)
