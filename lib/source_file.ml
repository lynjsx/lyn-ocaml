(** The names of Lyn's source files. card.lyno and card.lml are the same kind of file: an app may use either extension,
    or both side by side. "extension" in lyn.json says which one the generators write. *)

(** The extensions there are, the default first *)
let extensions = [ "lyno"; "lml" ]
let default = List.hd extensions

let is path = List.exists (fun e -> Filename.extension path = "." ^ e) extensions

(** Where a generator writes dir/name: the file that is there with either extension (so that a component never gets a
    second file beside its first), else a new one with ext *)
let target ~ext dir name =
  let path e = Filename.concat dir name ^ "." ^ e in
  let there p = match Unix.lstat p with _ -> true | exception Unix.Unix_error _ -> false in
  match List.find_opt there (List.map path extensions) with Some p -> p | None -> path ext
