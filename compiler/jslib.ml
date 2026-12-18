(** The library functions the browser has too, and how many values each takes. runtime/ocaml.js has them under these
    names with the dot as `_`. Whatever isn't here is the server's. *)

let table =
  [ (* Stdlib *)
    ("not", 1); ("compare", 2); ("min", 2); ("max", 2); ("abs", 1); ("abs_float", 1); ("succ", 1); ("pred", 1); ("fst", 1); ("snd", 1);
    ("ignore", 1); ("failwith", 1); ("invalid_arg", 1); ("raise", 1); ("string_of_int", 1); ("int_of_string", 1); ("int_of_string_opt", 1);
    ("string_of_float", 1); ("float_of_string", 1); ("float_of_string_opt", 1); ("string_of_bool", 1); ("bool_of_string", 1);
    ("bool_of_string_opt", 1); ("float_of_int", 1); ("float", 1); ("int_of_float", 1); ("truncate", 1); ("floor", 1); ("ceil", 1); ("sqrt", 1);
    ("exp", 1); ("log", 1); ("log10", 1); ("sin", 1); ("cos", 1); ("tan", 1); ("atan", 1); ("atan2", 2); ("mod_float", 2);
    ("int_of_char", 1); ("char_of_int", 1); ("ref", 1);
    (* List *)
    ("List.length", 1); ("List.is_empty", 1); ("List.hd", 1); ("List.tl", 1); ("List.nth", 2); ("List.nth_opt", 2); ("List.rev", 1);
    ("List.append", 2); ("List.rev_append", 2); ("List.concat", 1); ("List.flatten", 1); ("List.init", 2); ("List.cons", 2); ("List.iter", 2); ("List.iteri", 2);
    ("List.map", 2); ("List.mapi", 2); ("List.rev_map", 2); ("List.filter_map", 2); ("List.concat_map", 2); ("List.fold_left", 3); ("List.fold_right", 3);
    ("List.for_all", 2); ("List.exists", 2); ("List.mem", 2); ("List.find", 2); ("List.find_opt", 2); ("List.find_index", 2); ("List.find_map", 2); ("List.filter", 2);
    ("List.filteri", 2); ("List.partition", 2); ("List.assoc", 2); ("List.assoc_opt", 2); ("List.mem_assoc", 2); ("List.remove_assoc", 2);
    ("List.split", 1); ("List.combine", 2); ("List.sort", 2); ("List.stable_sort", 2); ("List.fast_sort", 2); ("List.sort_uniq", 2); ("List.map2", 3); ("List.iter2", 3); ("List.equal", 3);
    (* Array *)
    ("Array.length", 1); ("Array.get", 2); ("Array.to_list", 1); ("Array.of_list", 1); ("Array.map", 2); ("Array.mapi", 2); ("Array.iter", 2);
    ("Array.iteri", 2); ("Array.fold_left", 3); ("Array.append", 2); ("Array.concat", 1); ("Array.make", 2); ("Array.init", 2); ("Array.sub", 3); ("Array.exists", 2);
    ("Array.for_all", 2); ("Array.mem", 2);
    (* String *)
    ("String.length", 1); ("String.get", 2); ("String.sub", 3); ("String.concat", 2); ("String.cat", 2); ("String.trim", 1); ("String.make", 2);
    ("String.uppercase_ascii", 1); ("String.lowercase_ascii", 1); ("String.capitalize_ascii", 1); ("String.uncapitalize_ascii", 1);
    ("String.split_on_char", 2); ("String.contains", 2); ("String.index_opt", 2); ("String.starts_with", 2); ("String.ends_with", 2); ("String.equal", 2); ("String.compare", 2);
    ("String.map", 2); ("String.iter", 2); ("String.escaped", 1); ("String.for_all", 2); ("String.exists", 2);
    (* Char, Int, Float, Bool *)
    ("Char.code", 1); ("Char.chr", 1); ("Char.uppercase_ascii", 1); ("Char.lowercase_ascii", 1); ("Char.equal", 2); ("Char.compare", 2);
    ("Int.abs", 1); ("Int.min", 2); ("Int.max", 2); ("Int.to_string", 1); ("Int.equal", 2); ("Int.compare", 2); ("Int.to_float", 1); ("Int.of_float", 1);
    ("Float.abs", 1); ("Float.min", 2); ("Float.max", 2); ("Float.round", 1); ("Float.floor", 1); ("Float.ceil", 1); ("Float.trunc", 1); ("Float.to_string", 1);
    ("Float.of_int", 1); ("Float.to_int", 1); ("Float.of_string_opt", 1); ("Float.of_string", 1); ("Float.sqrt", 1); ("Float.pow", 2); ("Float.is_integer", 1); ("Float.is_nan", 1); ("Float.is_finite", 1); ("Float.equal", 2); ("Float.compare", 2); ("Float.rem", 2);
    ("Bool.not", 1); ("Bool.to_string", 1); ("Bool.equal", 2); ("Fun.id", 1); ("Fun.const", 2); ("Fun.negate", 1);
    (* Option, Result *)
    ("Option.get", 1); ("Option.value", 2); ("Option.map", 2); ("Option.bind", 2); ("Option.is_some", 1); ("Option.is_none", 1); ("Option.iter", 2);
    ("Option.to_list", 1); ("Option.some", 1); ("Option.join", 1); ("Option.fold", 3); ("Option.equal", 3);
    ("Result.is_ok", 1); ("Result.is_error", 1); ("Result.map", 2); ("Result.map_error", 2); ("Result.bind", 2); ("Result.value", 2); ("Result.to_option", 1); ("Result.get_ok", 1);
    (* Lyn *)
    ("classes", 1); ("contains", 2); ("url_encode", 1); ("refuse", 1); ("Event.value", 1); ("Event.checked", 1); ("Event.key", 1); ("Event.prevent", 1); ("Event.stop", 1); ("Event.field", 2);
    ("Event.fields", 1); ("Event.reset", 1); ("Event.shift", 1); ("Event.ctrl", 1); ("Event.files", 1); ("Event.set_data", 2); ("Event.data", 1);
    ("Browser.navigate", 1); ("Browser.load", 1); ("Browser.reload", 1); ("Browser.refresh", 1); ("Browser.confirm", 1); ("Browser.alert", 1); ("Browser.focus", 1); ("Browser.copy", 1); ("Browser.after", 2);
    ("Browser.log", 1); ("Browser.print", 1); ("Browser.today", 1); ("Browser.upload", 2); ("Browser.open_dialog", 1); ("Browser.close_dialog", 1); ("Browser.storage_get", 1); ("Browser.storage_set", 2) ]

(** Their labelled parameters: the place each label has *)
let labels =
  [ ("Option.value", [ ("default", 1) ]); ("Option.fold", [ ("none", 0); ("some", 1) ]); ("Result.value", [ ("default", 1) ]);
    ("String.starts_with", [ ("prefix", 0) ]); ("String.ends_with", [ ("suffix", 0) ]) ]

(** Those that wait for something: a handler goes on when they are done *)
let waits = [ "Browser.upload"; "Browser.copy" ]

(** Those that do something, which markup doesn't *)
let acts n =
  match String.index_opt n '.' with
  | Some i -> List.mem (String.sub n 0 i) [ "Event"; "Browser" ] && n <> "Browser.today"
  | None -> false

let constants =
  [ ("infinity", "Infinity"); ("neg_infinity", "-Infinity"); ("nan", "NaN"); ("epsilon_float", "2.220446049250313e-16");
    ("Float.pi", "3.141592653589793"); ("Float.infinity", "Infinity"); ("Float.neg_infinity", "-Infinity"); ("Float.nan", "NaN"); ("List.empty", "[]"); ("Option.none", "L.none"); ("String.empty", "\"\"") ]

let strip path = match path with "Stdlib" :: (_ :: _ as p) -> p | [ "Lyn"; "Prelude"; x ] -> [ x ] | "Lyn" :: "Prelude" :: p -> p | p -> p

let find path =
  let n = String.concat "." (strip path) in
  Option.map (fun a -> (n, a)) (List.assoc_opt n table)

let js_name n = "L." ^ String.map (fun c -> if c = '.' then '_' else c) n
