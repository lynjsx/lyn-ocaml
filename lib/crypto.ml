(** Pure OCaml SHA-256, HMAC-SHA256, PBKDF2-HMAC-SHA256, constant-time equality,
    Base64url, hex, OS CSPRNG (via C stub), and salted password hashing (H-15..H-17). *)

external random_bytes_raw : int -> bytes = "lyn_random_bytes"

let random_bytes n = Bytes.to_string (random_bytes_raw (max 0 n))

let hex_encode (s : string) : string =
  let tbl = "0123456789abcdef" in
  let n = String.length s in
  let out = Bytes.create (n * 2) in
  for i = 0 to n - 1 do
    let b = Char.code s.[i] in
    Bytes.set out (i * 2) tbl.[b lsr 4];
    Bytes.set out (i * 2 + 1) tbl.[b land 0x0f]
  done;
  Bytes.to_string out

let hex_decode (s : string) : string option =
  let n = String.length s in
  if n mod 2 <> 0 then None
  else
    let hex_val = function
      | '0' .. '9' as c -> Some (Char.code c - 48)
      | 'a' .. 'f' as c -> Some (Char.code c - 87)
      | 'A' .. 'F' as c -> Some (Char.code c - 55)
      | _ -> None
    in
    let out = Bytes.create (n / 2) in
    let ok = ref true in
    let i = ref 0 in
    while !ok && !i < n do
      match (hex_val s.[!i], hex_val s.[!i + 1]) with
      | Some hi, Some lo ->
          Bytes.set out (!i / 2) (Char.chr ((hi lsl 4) lor lo));
          i := !i + 2
      | _ -> ok := false
    done;
    if !ok then Some (Bytes.to_string out) else None

let random_hex n_bytes = hex_encode (random_bytes n_bytes)

let base64url_encode (s : string) : string =
  let tbl = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_" in
  let n = String.length s in
  let buf = Buffer.create (((n + 2) / 3) * 4) in
  let i = ref 0 in
  while !i < n do
    let b0 = Char.code s.[!i] in
    let b1 = if !i + 1 < n then Char.code s.[!i + 1] else 0 in
    let b2 = if !i + 2 < n then Char.code s.[!i + 2] else 0 in
    let v = (b0 lsl 16) lor (b1 lsl 8) lor b2 in
    Buffer.add_char buf tbl.[(v lsr 18) land 63];
    Buffer.add_char buf tbl.[(v lsr 12) land 63];
    if !i + 1 < n then Buffer.add_char buf tbl.[(v lsr 6) land 63];
    if !i + 2 < n then Buffer.add_char buf tbl.[v land 63];
    i := !i + 3
  done;
  Buffer.contents buf

let base64url_decode (s : string) : string option =
  let s = String.trim s in
  let n = String.length s in
  let dec = function
    | 'A' .. 'Z' as c -> Some (Char.code c - 65)
    | 'a' .. 'z' as c -> Some (Char.code c - 97 + 26)
    | '0' .. '9' as c -> Some (Char.code c - 48 + 52)
    | '-' | '+' -> Some 62
    | '_' | '/' -> Some 63
    | _ -> None
  in
  let clean_len =
    let l = ref n in
    while !l > 0 && s.[!l - 1] = '=' do decr l done;
    !l
  in
  let buf = Buffer.create ((clean_len * 3) / 4) in
  let ok = ref true in
  let i = ref 0 in
  while !ok && !i < clean_len do
    let rem = clean_len - !i in
    if rem = 1 then ok := false
    else
      match (dec s.[!i], dec s.[!i + 1]) with
      | Some a, Some b ->
          Buffer.add_char buf (Char.chr ((a lsl 2) lor (b lsr 4)));
          if rem >= 3 then (
            match dec s.[!i + 2] with
            | Some c ->
                Buffer.add_char buf (Char.chr (((b land 0x0f) lsl 4) lor (c lsr 2)));
                if rem >= 4 then (
                  match dec s.[!i + 3] with
                  | Some d -> Buffer.add_char buf (Char.chr (((c land 0x03) lsl 6) lor d))
                  | None -> ok := false)
            | None -> ok := false);
          i := !i + 4
      | _ -> ok := false
  done;
  if !ok then Some (Buffer.contents buf) else None

let random_token ?(bytes = 32) () = base64url_encode (random_bytes bytes)

let constant_time_eq (a : string) (b : string) : bool =
  let la = String.length a and lb = String.length b in
  let diff = ref (la lxor lb) in
  let m = min la lb in
  for i = 0 to m - 1 do
    diff := !diff lor (Char.code a.[i] lxor Char.code b.[i])
  done;
  !diff = 0

(* Pure OCaml FIPS 180-4 SHA-256 using Int32 *)
external sha256_raw : string -> string = "lyn_sha256"

let sha256_hex msg = hex_encode (sha256_raw msg)

let hmac_sha256_raw ~key msg =
  let k = if String.length key > 64 then sha256_raw key else key in
  let kpad = Bytes.make 64 '\x00' in
  Bytes.blit_string k 0 kpad 0 (String.length k);
  let ipad = Bytes.create 64 and opad = Bytes.create 64 in
  for i = 0 to 63 do
    let b = Char.code (Bytes.get kpad i) in
    Bytes.set ipad i (Char.chr (b lxor 0x36));
    Bytes.set opad i (Char.chr (b lxor 0x5c))
  done;
  let inner = sha256_raw (Bytes.to_string ipad ^ msg) in
  sha256_raw (Bytes.to_string opad ^ inner)

let hmac_sha256_hex ~key msg = hex_encode (hmac_sha256_raw ~key msg)

external pbkdf2 : string -> string -> int -> int -> string = "lyn_pbkdf2"

let pbkdf2_hmac_sha256 ~password ~salt ~iterations ~dk_len = pbkdf2 password salt iterations dk_len

(** What OWASP asks of PBKDF2 with SHA-256 *)
let default_pbkdf2_iterations = 600_000

let hash_password ?(iterations = default_pbkdf2_iterations) password =
  let salt = random_bytes 16 in
  let dk = pbkdf2_hmac_sha256 ~password ~salt ~iterations ~dk_len:32 in
  Printf.sprintf "$lyn$pbkdf2-sha256$%d$%s$%s" iterations (base64url_encode salt) (base64url_encode dk)

let verify_password password encoded =
  match String.split_on_char '$' encoded with
  | [ ""; "lyn"; "pbkdf2-sha256"; iter_s; salt_b64; hash_b64 ] ->
      (match (int_of_string_opt iter_s, base64url_decode salt_b64, base64url_decode hash_b64) with
      | Some iterations, Some salt, Some expected when iterations >= 1000 && iterations <= 2_000_000 ->
          let dk = pbkdf2_hmac_sha256 ~password ~salt ~iterations ~dk_len:(String.length expected) in
          constant_time_eq dk expected
      | _ -> false)
  | _ -> false

let sign_token ~secret payload =
  let b64 = base64url_encode payload in
  let sig_b64 = base64url_encode (hmac_sha256_raw ~key:secret b64) in
  b64 ^ "." ^ sig_b64

let verify_token ~secret token =
  match String.split_on_char '.' token with
  | [ b64; sig_b64 ] ->
      let expected = base64url_encode (hmac_sha256_raw ~key:secret b64) in
      if constant_time_eq sig_b64 expected then base64url_decode b64 else None
  | _ -> None
