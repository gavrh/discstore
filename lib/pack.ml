let magic = "DSPK\x01\x00\x00\x00"
let empty_blob () = magic

let has_valid_header data =
  String.length data >= String.length magic
  && String.sub data 0 (String.length magic) = magic

let append_frame ~blob ~frame =
  let offset = String.length blob in
  let result = blob ^ frame in
  (result, offset, String.length frame)
