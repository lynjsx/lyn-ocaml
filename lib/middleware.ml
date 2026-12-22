(** What runs around every request, before Lyn answers it:

      let () = Middleware.use ~name:"timing" (fun next r ->
        let t = Unix.gettimeofday () in
        let a = next r in
        Response.with_header "Server-Timing" (Printf.sprintf "app;dur=%.1f" ((Unix.gettimeofday () -. t) *. 1000.)) a)

    The first one added is the outermost. *)

type t = (Http.Request.t -> Http.Response.t) -> Http.Request.t -> Http.Response.t

let all : (string * t) list ref = ref []

let use ?name (f : t) =
  let name = match name with Some n -> n | None -> Printf.sprintf "middleware %d" (List.length !all + 1) in
  all := !all @ [ (name, f) ]

let names () = List.map fst !all

(** answer, inside every middleware *)
let wrap answer = List.fold_right (fun (_, m) inner -> m inner) !all answer
