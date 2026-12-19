type t = {
  channel_id : string;
  message_id : string;
  attachment_id : string;
  filename : string;
}

let prefix = "discord.v1"

let is_unreserved c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '-' || c = '_' || c = '.' || c = '~'

let pct_encode value =
  let buffer = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      if is_unreserved c then Buffer.add_char buffer c
      else Buffer.add_string buffer (Printf.sprintf "%%%02X" (Char.code c)))
    value;
  Buffer.contents buffer

let hex_value c =
  if c >= '0' && c <= '9' then Some (Char.code c - Char.code '0')
  else if c >= 'a' && c <= 'f' then Some (Char.code c - Char.code 'a' + 10)
  else if c >= 'A' && c <= 'F' then Some (Char.code c - Char.code 'A' + 10)
  else None

let pct_decode value =
  let length = String.length value in
  let buffer = Buffer.create length in
  let rec loop index =
    if index >= length then Some (Buffer.contents buffer)
    else if value.[index] = '%' then
      if index + 2 >= length then None
      else
        match (hex_value value.[index + 1], hex_value value.[index + 2]) with
        | Some high, Some low ->
            Buffer.add_char buffer (Char.chr ((high lsl 4) lor low));
            loop (index + 3)
        | _ -> None
    else begin
      Buffer.add_char buffer value.[index];
      loop (index + 1)
    end
  in
  loop 0

let encode location =
  String.concat ":"
    [
      prefix;
      pct_encode location.channel_id;
      pct_encode location.message_id;
      pct_encode location.attachment_id;
      pct_encode location.filename;
    ]

let parse value =
  match String.split_on_char ':' value with
  | [ version; channel_id; message_id; attachment_id; filename ]
    when version = prefix -> (
      match
        ( pct_decode channel_id,
          pct_decode message_id,
          pct_decode attachment_id,
          pct_decode filename )
      with
      | Some channel_id, Some message_id, Some attachment_id, Some filename
        when channel_id <> "" && message_id <> "" && attachment_id <> ""
             && filename <> "" ->
          Some { channel_id; message_id; attachment_id; filename }
      | _ -> None)
  | _ -> None
