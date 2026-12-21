let format_version = 1
let nonce_length = 12
let tag_length = 16
let key_length = 32
let header_length = 1 + 1 + 1 + nonce_length + 8
let random_bytes n = Cryptokit.Random.string Cryptokit.Random.secure_rng n

let hex_encode s =
  let out = Bytes.create (String.length s * 2) in
  let digit n =
    Char.chr (if n < 10 then Char.code '0' + n else Char.code 'a' + n - 10)
  in
  String.iteri
    (fun i c ->
      let v = Char.code c in
      Bytes.set out (2 * i) (digit (v lsr 4));
      Bytes.set out ((2 * i) + 1) (digit (v land 0xf)))
    s;
  Bytes.unsafe_to_string out

let hex_decode s =
  let value c =
    if c >= '0' && c <= '9' then Some (Char.code c - Char.code '0')
    else if c >= 'a' && c <= 'f' then Some (Char.code c - Char.code 'a' + 10)
    else if c >= 'A' && c <= 'F' then Some (Char.code c - Char.code 'A' + 10)
    else None
  in
  let len = String.length s in
  if len mod 2 <> 0 then Result.Error "odd-length hex string"
  else
    let out = Bytes.create (len / 2) in
    let rec loop i =
      if i >= len then Result.Ok (Bytes.unsafe_to_string out)
      else
        match (value s.[i], value s.[i + 1]) with
        | Some hi, Some lo ->
            Bytes.set out (i / 2) (Char.chr ((hi lsl 4) lor lo));
            loop (i + 2)
        | _ -> Result.Error "invalid hex string"
    in
    loop 0

let random_hex n = hex_encode (random_bytes n)
let random_id () = random_hex 16

let constant_time_equal a b =
  if String.length a <> String.length b then false
  else
    let diff = ref 0 in
    for i = 0 to String.length a - 1 do
      diff := !diff lor (Char.code a.[i] lxor Char.code b.[i])
    done;
    !diff = 0

module Blake2b_256 = Digestif.Make_BLAKE2B (struct
  let digest_size = 32
end)

let blake2b_256 data = Blake2b_256.digest_string data |> Blake2b_256.to_hex

let digest_raw data =
  Blake2b_256.digest_string data |> Blake2b_256.to_raw_string

let parse_master_key value =
  let value = String.trim value in
  let raw =
    if String.length value = 64 then
      match hex_decode value with
      | Result.Ok raw -> Result.Ok raw
      | Result.Error e -> Result.Error e
    else
      Result.Error
        (Printf.sprintf
           "master key must be 64 hex characters (32 bytes), got %d"
           (String.length value))
  in
  match raw with
  | Result.Ok raw when String.length raw = key_length -> Result.Ok raw
  | Result.Ok _ -> Result.Error "master key has wrong length"
  | Result.Error e -> Result.Error e

let aes_gcm_encrypt ~key ~nonce ~header plaintext =
  let transform =
    Cryptokit.AEAD.aes_gcm ~header ~iv:nonce key Cryptokit.AEAD.Encrypt
  in
  transform#put_string plaintext;
  let tag = transform#finish_and_get_tag in
  let body = transform#get_string in
  body ^ tag

let aes_gcm_decrypt ~key ~nonce ~header ciphertext_and_tag =
  let len = String.length ciphertext_and_tag in
  if len < tag_length then Result.Error "ciphertext is too short"
  else
    let ciphertext = String.sub ciphertext_and_tag 0 (len - tag_length) in
    let tag = String.sub ciphertext_and_tag (len - tag_length) tag_length in
    let transform =
      Cryptokit.AEAD.aes_gcm ~header ~iv:nonce key Cryptokit.AEAD.Decrypt
    in
    transform#put_string ciphertext;
    let computed = transform#finish_and_get_tag in
    let plaintext = transform#get_string in
    if constant_time_equal computed tag then Result.Ok plaintext
    else Result.Error "authentication failed"

let generate_key () = random_bytes key_length
let wrap_aad = "DSWK1"

let wrap_key ~master_key ~key =
  if String.length key <> key_length then failwith "data key has wrong length";
  let master =
    match parse_master_key master_key with
    | Result.Ok raw -> raw
    | Result.Error e -> failwith e
  in
  let nonce = random_bytes nonce_length in
  let ct = aes_gcm_encrypt ~key:master ~nonce ~header:wrap_aad key in
  "DSWK1:" ^ hex_encode nonce ^ ":" ^ hex_encode ct

let unwrap_key ~master_key wrapped =
  let master =
    match parse_master_key master_key with
    | Result.Ok raw -> Result.Ok raw
    | Result.Error e -> Result.Error e
  in
  match master with
  | Result.Error e -> Result.Error e
  | Result.Ok master -> (
      let parts = String.split_on_char ':' wrapped in
      match parts with
      | [ "DSWK1"; nonce_hex; ct_hex ] -> (
          match (hex_decode nonce_hex, hex_decode ct_hex) with
          | Result.Ok nonce, Result.Ok ct
            when String.length nonce = nonce_length -> (
              match aes_gcm_decrypt ~key:master ~nonce ~header:wrap_aad ct with
              | Result.Ok key when String.length key = key_length ->
                  Result.Ok key
              | Result.Ok _ -> Result.Error "wrapped key has wrong length"
              | Result.Error e -> Result.Error e)
          | Result.Ok _, Result.Ok _ ->
              Result.Error "wrapped key nonce has wrong length"
          | Result.Error e, _ | _, Result.Error e -> Result.Error e)
      | _ -> Result.Error "invalid wrapped key format")

type sealed = {
  container : string;
  nonce : string;
  codec : Codec.t;
  flags : int;
  plaintext_size : int;
}

let seal ~key ~codec ~flags ~level plaintext =
  let nonce = random_bytes nonce_length in
  let plaintext_size = String.length plaintext in
  let compressed = Codec.compress ~level codec plaintext in
  let prefix = Bytes.create header_length in
  Bytes.set prefix 0 (Char.chr format_version);
  Bytes.set prefix 1 (Char.chr (Codec.to_int codec));
  Bytes.set prefix 2 (Char.chr (flags land 0xff));
  Bytes.blit_string nonce 0 prefix 3 nonce_length;
  Bytes.set_int64_be prefix 15 (Int64.of_int plaintext_size);
  let header = Bytes.unsafe_to_string prefix in
  let body = aes_gcm_encrypt ~key ~nonce ~header compressed in
  {
    container = header ^ body;
    nonce = hex_encode nonce;
    codec;
    flags;
    plaintext_size;
  }

type header = {
  version : int;
  codec : Codec.t;
  flags : int;
  nonce : string;
  plaintext_size : int;
}

let parse_header container =
  if String.length container < header_length then
    Result.Error "chunk container is too short"
  else
    let version = Char.code container.[0] in
    match Codec.of_int (Char.code container.[1]) with
    | None -> Result.Error "unknown codec byte"
    | Some codec ->
        let flags = Char.code container.[2] in
        let nonce =
          hex_encode (String.sub container 3 nonce_length)
        in
        let plaintext_size_i64 = String.get_int64_be container 15 in
        if
          plaintext_size_i64 < 0L
          || plaintext_size_i64 > Int64.of_int max_int
        then Result.Error "invalid plaintext length"
        else
          Result.Ok
            {
              version;
              codec;
              flags;
              nonce;
              plaintext_size = Int64.to_int plaintext_size_i64;
            }

let unseal ~key container =
  if String.length container < header_length + tag_length then
    Result.Error "chunk container is too short"
  else if Char.code container.[0] <> format_version then
    Result.Error "unsupported chunk format version"
  else
    let codec =
      match Codec.of_int (Char.code container.[1]) with
      | Some codec -> Result.Ok codec
      | None -> Result.Error "unknown codec byte"
    in
    match codec with
    | Result.Error e -> Result.Error e
    | Result.Ok codec -> (
        let flags = Char.code container.[2] in
        let nonce = String.sub container 3 nonce_length in
        let plaintext_size_i64 = String.get_int64_be container 15 in
        let plaintext_size =
          if
            plaintext_size_i64 < 0L || plaintext_size_i64 > Int64.of_int max_int
          then None
          else Some (Int64.to_int plaintext_size_i64)
        in
        match plaintext_size with
        | None -> Result.Error "invalid plaintext length"
        | Some plaintext_size -> (
            let header = String.sub container 0 header_length in
            let body =
              String.sub container header_length
                (String.length container - header_length)
            in
            match aes_gcm_decrypt ~key ~nonce ~header body with
            | Result.Error e -> Result.Error e
            | Result.Ok compressed -> (
                try
                  let plaintext =
                    Codec.decompress ~plaintext_size codec compressed
                  in
                  if String.length plaintext <> plaintext_size then
                    Result.Error "decompressed size mismatch"
                  else Result.Ok (plaintext, codec, flags)
                with exn ->
                  Result.Error
                    ("decompression failed: " ^ Printexc.to_string exn))))

let chunk_id data = blake2b_256 data
