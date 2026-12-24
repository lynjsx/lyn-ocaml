(** Text between tags *)

let void = [ "area"; "base"; "br"; "col"; "embed"; "hr"; "img"; "input"; "link"; "meta"; "source"; "track"; "wbr" ]

let named =
  [ ("amp", "&"); ("lt", "<"); ("gt", ">"); ("quot", "\""); ("apos", "'"); ("nbsp", "\u{a0}"); ("copy", "©"); ("reg", "®");
    ("trade", "™"); ("middot", "·"); ("bull", "•"); ("hellip", "…"); ("ndash", "–"); ("mdash", "—"); ("times", "×");
    ("divide", "÷"); ("plusmn", "±"); ("deg", "°"); ("euro", "€"); ("pound", "£"); ("yen", "¥"); ("cent", "¢"); ("sect", "§");
    ("para", "¶"); ("laquo", "«"); ("raquo", "»"); ("lsquo", "‘"); ("rsquo", "’"); ("ldquo", "“"); ("rdquo", "”");
    ("larr", "←"); ("uarr", "↑"); ("rarr", "→"); ("darr", "↓"); ("harr", "↔"); ("check", "✓"); ("cross", "✗"); ("infin", "∞");
    ("ne", "≠"); ("le", "≤"); ("ge", "≥"); ("shy", "\u{ad}"); ("ensp", "\u{2002}"); ("emsp", "\u{2003}"); ("thinsp", "\u{2009}") ]

let decode s =
  if not (String.contains s '&') then s
  else
    let b = Buffer.create (String.length s) in
    let n = String.length s in
    let rec go i =
      if i < n then
        let semi = if s.[i] = '&' then String.index_from_opt s i ';' else None in
        match semi with
        | Some q when q - i <= 10 -> (
            let w = String.sub s (i + 1) (q - i - 1) in
            let code =
              if w <> "" && w.[0] = '#' then
                let d = String.sub w 1 (String.length w - 1) in
                let d = if d <> "" && (d.[0] = 'x' || d.[0] = 'X') then "0x" ^ String.sub d 1 (String.length d - 1) else d in
                match int_of_string_opt d with
                | Some u when Uchar.is_valid u ->
                    let b = Buffer.create 4 in
                    Buffer.add_utf_8_uchar b (Uchar.of_int u);
                    Some (Buffer.contents b)
                | _ -> None
              else List.assoc_opt w named
            in
            match code with Some c -> Buffer.add_string b c; go (q + 1) | None -> Buffer.add_char b '&'; go (i + 1))
        | _ -> Buffer.add_char b s.[i]; go (i + 1)
    in
    go 0;
    Buffer.contents b

(** Line breaks with the white space around them aren't shown: what stands on several lines is joined with a space,
    as everywhere else JSX is written. *)
let clean s =
  if not (String.contains s '\n') then s
  else
    let blank c = c = ' ' || c = '\t' || c = '\r' in
    let left s = let n = String.length s in let rec go i = if i < n && blank s.[i] then go (i + 1) else String.sub s i (n - i) in go 0 in
    let right s = let rec go i = if i > 0 && blank s.[i - 1] then go (i - 1) else String.sub s 0 i in go (String.length s) in
    let lines = String.split_on_char '\n' s in
    let last = List.length lines - 1 in
    List.mapi (fun i l -> if i = 0 then right l else if i = last then left l else left (right l)) lines
    |> List.filter (fun l -> l <> "")
    |> String.concat " "

(** The events that elements have. Another one is allowed (one of the app's own), but not a slip of the pen in one of these. *)
let events =
  [
    "Click"; "DblClick"; "DoubleClick"; "AuxClick"; "ContextMenu"; "MouseDown"; "MouseUp"; "MouseMove"; "MouseOver"; "MouseOut"; "MouseEnter";
    "MouseLeave"; "Wheel"; "KeyDown"; "KeyUp"; "KeyPress"; "Focus"; "Blur"; "FocusIn"; "FocusOut"; "Input"; "BeforeInput"; "Change"; "Submit"; "Reset";
    "Invalid"; "Select"; "SelectStart"; "SelectionChange"; "Search"; "FormData"; "TouchStart"; "TouchEnd"; "TouchMove"; "TouchCancel"; "PointerDown";
    "PointerUp"; "PointerMove"; "PointerOver"; "PointerOut"; "PointerEnter"; "PointerLeave"; "PointerCancel"; "PointerRawUpdate"; "GotPointerCapture";
    "LostPointerCapture"; "Drag"; "DragStart"; "DragEnd"; "DragEnter"; "DragLeave"; "DragOver"; "Drop"; "Copy"; "Cut"; "Paste"; "Scroll"; "ScrollEnd";
    "ScrollSnapChange"; "Resize"; "Load"; "LoadStart"; "LoadEnd"; "Error"; "Abort"; "Toggle"; "BeforeToggle"; "BeforeMatch"; "Close"; "Cancel"; "Show";
    "Command"; "Play"; "Playing"; "Pause"; "Ended"; "Seeking"; "Seeked"; "TimeUpdate"; "VolumeChange"; "Waiting"; "Stalled"; "Suspend"; "Progress";
    "RateChange"; "DurationChange"; "LoadedData"; "LoadedMetadata"; "CanPlay"; "CanPlayThrough"; "Emptied"; "Encrypted"; "CueChange"; "CompositionStart";
    "CompositionUpdate"; "CompositionEnd"; "AnimationStart"; "AnimationEnd"; "AnimationIteration"; "AnimationCancel"; "TransitionStart"; "TransitionEnd";
    "TransitionRun"; "TransitionCancel"; "FullscreenChange"; "FullscreenError"; "SlotChange"; "Mount" ]
