(** Settings from the environment, and from a .env file beside the app. The environment wins. *)

let file : (string, string) Hashtbl.t = Hashtbl.create 16

let load path =
  match open_in_bin path with
  | exception Sys_error _ -> ()
  | ic ->
      let s = Fun.protect ~finally:(fun () -> close_in ic) (fun () -> really_input_string ic (in_channel_length ic)) in
      List.iter
        (fun l ->
          let l = String.trim l in
          let l = if String.starts_with ~prefix:"export " l then String.sub l 7 (String.length l - 7) else l in
          match String.index_opt l '=' with
          | Some i when i > 0 && l.[0] <> '#' ->
              let v = String.trim (String.sub l (i + 1) (String.length l - i - 1)) in
              let n = String.length v in
              let v = if n >= 2 && (v.[0] = '"' || v.[0] = '\'') && v.[n - 1] = v.[0] then String.sub v 1 (n - 2) else v in
              Hashtbl.replace file (String.trim (String.sub l 0 i)) v
          | _ -> ())
        (String.split_on_char '\n' s)

let get name = match Sys.getenv_opt name with Some v -> Some v | None -> Hashtbl.find_opt file name
let string ?(default = "") name = Option.value ~default (get name)

let int ~default name =
  match get name with
  | None | Some "" -> default
  | Some s -> ( match int_of_string_opt (String.trim s) with Some i -> i | None -> failwith (Printf.sprintf "%s is %S, which isn't a whole number" name s))

(** What runs without LYN_ENV: development under `lyno serve`, production for the program `lyno build` made *)
let fallback = ref "development"

(** LYN_ENV=production. Anything that isn't a known word is refused at the start: a misspelled "prodution" must not
    run with the doors of development open. *)
let env () =
  match String.lowercase_ascii (String.trim (string "LYN_ENV")) with
  | "production" | "prod" -> "production"
  | "" -> !fallback
  | "development" | "dev" -> "development"
  | "test" -> "test"
  | e -> failwith (Printf.sprintf "LYN_ENV is %S: it is production, development or test" e)

let production () = env () = "production"

let made = lazy (Crypto.random_hex 32)

(** What cookies and links are signed with. In production it has to be given; elsewhere one is kept in .lyn-cache. *)
let key () =
  match get "APP_KEY" with
  | Some k when k <> "" ->
      if production () then (
        let seen = Hashtbl.create 16 in
        String.iter (fun c -> Hashtbl.replace seen c ()) k;
        if String.length k < 32 || Hashtbl.length seen < 8 then failwith "APP_KEY is too easy to guess: make one with `lyno key`");
      k
  | _ -> if production () then failwith "APP_KEY is missing: make one with `lyno key` and put it in the environment" else Lazy.force made
