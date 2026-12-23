(** What a demo of the Online Explorer may do: somebody's code from a repository, built and drawn on this computer. What
    it may use is a list, and everything else fails. Its build may run the compiler, read the system and OCaml, and
    write in its own folder; the program that comes of it may read that folder and the system's libraries, and draw its
    page. Neither has a network: Studio's own API is one connection away. It is a layer and no container, so Studio
    still asks first, and the demo's source is looked through before (compiler/demo.ml).

    macOS has its sandbox for this, Linux Landlock and seccomp. Where there is none of them no demo is drawn. *)

external system : unit -> string = "lyn_system"
external no_files : unit -> string = "lyn_no_files"
external sandbox_init : string -> string = "lyn_sandbox_init"
external has_landlock : unit -> string = "lyn_has_landlock"
external landlock : (string * int) array -> string = "lyn_landlock"
external seccomp : bool -> string = "lyn_seccomp"

type may = Read | Run (* read, and run what is there *) | All

(** The folders and files of a build and of a drawing: the system's, on either system *)
let build_system = [ "/usr"; "/bin"; "/sbin"; "/lib"; "/lib32"; "/libx32"; "/lib64"; "/etc"; "/opt"; "/nix"; "/gnu"; "/dev"; "/System"; "/Library"; "/Applications"; "/var/db"; "/var/select" ]
let draw_system =
  [ "/usr/lib"; "/usr/share"; "/lib"; "/lib32"; "/libx32"; "/lib64"; "/nix"; "/gnu"; "/etc/ld.so.cache"; "/etc/localtime"; "/System"; "/opt"; "/usr/local/lib"; "/var/db/timezone"; "/dev/null"; "/dev/random"; "/dev/urandom" ]

let real p = try Some (Unix.realpath p) with Unix.Unix_error _ -> None

(** Each path as it really is called; without those that aren't there, and those the demo's folder is in: the app may
    be around it *)
let paths dir l =
  List.filter_map
    (fun (p, may) ->
      match real p with
      | Some p when p <> "/" && not (String.starts_with ~prefix:(p ^ "/") dir) -> Some (p, may)
      | _ -> None)
    l

(** macOS: a build may do what isn't refused, a drawing only what is listed *)
let profile ~build l =
  let quoted p = let b = Buffer.create 64 in String.iter (fun c -> if c = '"' || c = '\\' then Buffer.add_char b '\\'; Buffer.add_char b c) p; "\"" ^ Buffer.contents b ^ "\"" in
  let list f = String.concat "" (List.filter_map (fun (p, may) -> if f may then Some (" (subpath " ^ quoted p ^ ")") else None) l) in
  let read = list (fun _ -> true) and write = list (fun m -> m = All) in
  if build then
    "(version 1)(allow default)(deny network*)(deny file-read-data)(deny file-write*)(allow file-read-data (literal \"/\")" ^ read ^ ")(allow file-write* (literal \"/dev/null\")" ^ write ^ ")"
  else
    "(version 1)(deny default)(allow file-read-metadata)(allow sysctl-read)(allow process-info* signal (target self))(allow file-read* file-map-executable (literal \"/\")" ^ read ^ ")"

(** Why no demo is drawn on this system, if so *)
let missing () =
  match system () with
  | "macos" -> None
  | "linux" -> (match has_landlock () with "" -> None | why -> Some why)
  | _ -> Some "there is no way to do that on this system"

exception Can't of string

(** From here on, for good, and for all that this process starts *)
let start ~build dir more =
  let must = function "" -> () | why -> raise (Can't why) in
  let dir = match real dir with Some d -> d | None -> raise (Can't (dir ^ " isn't there")) in
  let system_folders = if build then List.map (fun p -> (p, Run)) build_system else List.map (fun p -> (p, Read)) draw_system in
  let l = ((dir, if build then All else Read) :: paths dir (system_folders @ more)) in
  if not build then must (no_files ());
  match system () with
  | "macos" -> must (sandbox_init (profile ~build l))
  | "linux" ->
      let l = if build then ("/dev/null", All) :: l else l in
      must (landlock (Array.of_list (List.map (fun (p, m) -> (p, match m with Read -> 0 | Run -> 1 | All -> 2)) l)));
      must (seccomp (not build))
  | _ -> must (Option.value ~default:"" (missing ()))

(** Set for a demo's program: it draws the page of LYN_RENDER as one *)
let variable = "LYN_DEMO"

let demo = ref false

(** What stopped the page: a demo's program has no log that somebody reads *)
let failed : exn option ref = ref None

(** In the demo's program, before any code of the demo: its files come after lyn's in the program *)
let program () =
  if Sys.getenv_opt variable = Some "1" then (
    demo := true;
    match start ~build:false (Sys.getcwd ()) [] with
    | () -> ()
    | exception Can't why -> prerr_endline ("It isn't run: " ^ why); exit 3)
