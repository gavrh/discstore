type t = Stored | Zstd

let to_int = function Stored -> 0 | Zstd -> 1
let of_int = function 0 -> Some Stored | 1 -> Some Zstd | _ -> None
let to_string = function Stored -> "stored" | Zstd -> "zstd"
let char_of = function Stored -> 's' | Zstd -> 'z'
let of_char = function 's' -> Some Stored | 'z' -> Some Zstd | _ -> None

let starts_with ~prefix s =
  let plen = String.length prefix in
  String.length s >= plen && String.sub s 0 plen = prefix

let compressed_magics =
  [
    "\xff\xd8\xff";
    "\x89PNG\r\n\x1a\n";
    "GIF87a";
    "GIF89a";
    "RIFF";
    "PK\x03\x04";
    "\x1f\x8b";
    "ID3";
    "\xff\xfb";
    "fLaC";
    "OggS";
    "\x1a\x45\xdf\xa3";
    "\x28\xb5\x2f\xfd";
    "\xfd7zXZ\x00";
    "BZh";
    "7z\xbc\xaf\x27\x1c";
    "Rar!";
  ]

let has_compressed_magic data =
  List.exists (fun magic -> starts_with ~prefix:magic data) compressed_magics

let sample_size = 64 * 1024

let sample_of data =
  let len = String.length data in
  if len <= sample_size then data
  else begin
    let half = sample_size / 2 in
    let middle = (len - half) / 2 in
    String.sub data 0 half ^ String.sub data middle half
  end

let choose ~level data =
  let len = String.length data in
  if len = 0 then Stored
  else if has_compressed_magic data then Stored
  else
    let sample = sample_of data in
    let compressed = Zstd.compress ~level sample in
    if String.length compressed < String.length sample then Zstd else Stored

let compress ~level codec data =
  match codec with Stored -> data | Zstd -> Zstd.compress ~level data

let decompress ~plaintext_size codec data =
  match codec with
  | Stored -> data
  | Zstd -> Zstd.decompress plaintext_size data
