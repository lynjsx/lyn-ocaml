(* The CRUD generator's names and fields: what Studio's "Generate CRUD" turns a model and a field list into *)

module K = Lyn.Crud

let refused f = match f () with _ -> "" | exception Failure m -> m

let () = Test.case "a field list" (fun () ->
  Test.same (K.parse_fields "title:string, done:BOOL , price,, id:int, notes : text") [ ("title", "string"); ("done", "bool"); ("price", "string"); ("notes", "text") ];
  Test.same (K.parse_fields "") [];
  Test.same (K.parse_fields " , ") [];
  Test.check "a name that isn't one" (Test.contains (refused (fun () -> K.parse_fields "Title")) "isn't a field name");
  Test.check "a name that starts with a digit" (Test.contains (refused (fun () -> K.parse_fields "1x:int")) "isn't a field name");
  Test.check "a name with a space or é" (Test.contains (refused (fun () -> K.parse_fields "a b, é")) "isn't a field name");
  Test.check "_ alone" (Test.contains (refused (fun () -> K.parse_fields "_:int")) "\"_\" isn't a field name");
  Test.check "a type that isn't one" (Test.contains (refused (fun () -> K.parse_fields "x:money")) "isn't a type");
  Test.check "twice" (Test.contains (refused (fun () -> K.parse_fields "a, b, a:int")) "a is there twice");
  Test.same (K.parse_fields "_private:int, a1") [ ("_private", "int"); ("a1", "string") ])

let () = Test.case "tables, components and records from a model's name" (fun () ->
  Test.same
    (List.map K.table_name [ "BlogPost"; "blog_post"; "blog_posts"; "order-item"; "City"; "Day"; "Box"; "Address"; "Big Box"; "category"; "key"; "x"; "URLMap"; "  Note  "; " A B" ])
    [ "blog_posts"; "blog_posts"; "blog_posts"; "order_items"; "cities"; "days"; "boxs"; "address"; "big_boxs"; "categories"; "keys"; "xs"; "u_r_l_maps"; "notes"; "a_bs" ];
  Test.same (List.map K.component_name [ "BlogPost"; "city" ]) [ "BlogPostsPage"; "CitiesPage" ];
  Test.same (List.map K.singular [ "cities"; "classes"; "boxes"; "matches"; "wishes"; "buzzes"; "status"; "analysis"; "boss"; "posts"; "s"; "data"; "ies" ])
    [ "city"; "class"; "box"; "match"; "wish"; "buzz"; "status"; "analysis"; "boss"; "post"; "s"; "data"; "ie" ];
  List.iter (fun m -> Test.check (m ^ " isn't a table's name") (Test.contains (refused (fun () -> K.table_name m)) "isn't a name for a table")) [ ""; "9lives"; "_"; "Ünï"; "a;b"; "\"" ];
  Test.same (List.map K.ml [ "done"; "type"; "end"; "state"; "key"; "title" ]) [ "done_"; "type_"; "end_"; "state_"; "key_"; "title" ];
  Test.same (List.map K.label [ "first_name"; "_x__y_"; "a" ]) [ "First Name"; "X Y"; "A" ])

let col ?(null = false) ?default ?(pk = false) name ty : Json.t =
  Obj [ ("name", Str name); ("type", Str ty); ("nullable", Bool null); ("default", match default with Some d -> Str d | None -> Null); ("pk", Bool pk) ]
let id = col "id" "INTEGER" ~pk:true ~null:true
let fields_of ?named cols = K.of_table ?named "things" (id :: cols)

let () = Test.case "the fields of a table that is there, by their SQL types" (fun () ->
  let fields, left = fields_of
       [ col "title" "VARCHAR(80)"; col "qty" "int"; col "is_on" "BOOLEAN"; col "price" "DECIMAL(10,2)"; col "w" "double precision"; col "r" "REAL"; col "f" "FLOAT";
         col "n" "NUMERIC"; col "due" "date"; col "at" "DATETIME"; col "email" "TEXT"; col "x" "" ] in
  Test.same (List.map (fun (f : K.field) -> (f.name, f.kind)) fields)
    [ ("title", "string"); ("qty", "int"); ("is_on", "bool"); ("price", "float"); ("w", "float"); ("r", "float"); ("f", "float"); ("n", "float"); ("due", "date"); ("at", "string"); ("email", "email"); ("x", "string") ];
  Test.same left [];
  let fields, _ = fields_of [ col "a" "TEXT" ~null:true; col "b" "TEXT" ~default:"''"; col "c" "TEXT" ] in
  Test.same (List.map (fun (f : K.field) -> (f.null, f.needed)) fields) [ (true, true); (false, false); (false, true) ];
  (* whole numbers that a browser would round are texts of the page; ids like that are none it can find a row by *)
  let big = function Json.Obj l -> Json.Obj (l @ [ ("big", Bool true) ]) | c -> c in
  Test.same (List.map (fun (f : K.field) -> f.kind) (fst (fields_of [ big (col "n" "BIGINT"); col "m" "INTEGER"; big (col "is_on" "BOOLEAN") ]))) [ "long"; "int"; "bool" ];
  Test.check "ids past 2^53" (Test.contains (refused (fun () -> K.of_table "things" [ big id; col "name" "TEXT" ])) "ids past 9007199254740991"))

let () = Test.case "what a page of a table that is there leaves out, and says so" (fun () ->
  let fields, left = fields_of [ col "name" "TEXT"; col "password_hash" "TEXT"; col "remember_token" "TEXT" ~null:true; col "api_key" "TEXT" ~default:"''"; col "unit price" "REAL"; col "photo" "BLOB" ~null:true; col "_" "TEXT" ~null:true ] in
  Test.same (List.map (fun (f : K.field) -> f.name) fields, List.map fst left) ([ "name" ], [ "password_hash"; "remember_token"; "api_key"; "unit price"; "photo"; "_" ]);
  let why n = List.assoc n left in
  Test.check "a secret's name" (List.for_all (fun n -> Test.contains (why n) "a secret's") [ "password_hash"; "remember_token"; "api_key" ]);
  Test.same (List.filter (fun (_, w) -> Test.contains w "NOT NULL") left |> List.map fst) [ "password_hash"; "unit price" ];
  Test.check "bytes, and a name" (Test.contains (why "photo") "bytes" && Test.contains (why "unit price") "its name isn't one");
  let rights = [ "role"; "roles"; "is_admin"; "is_staff"; "is_superuser"; "admin"; "permissions" ] in
  let fields, left = fields_of (List.map (fun n -> col n "TEXT") ("name" :: "roll" :: rights)) in
  Test.same (List.map (fun (f : K.field) -> f.name) fields, List.map fst left) ([ "name"; "roll" ], rights);
  Test.check "who may do what" (List.for_all (fun (_, w) -> Test.contains w "who may do what" && Test.contains w "NOT NULL") left);
  Test.same (List.map (fun (f : K.field) -> f.name) (fst (fields_of ~named:[ ("role", "string") ] [ col "role" "TEXT" ]))) [ "role" ];
  (* what the developer names is taken as named *)
  let fields, left = fields_of ~named:[ ("password_hash", "string") ] [ col "name" "TEXT"; col "password_hash" "TEXT"; col "born" "DATE" ~null:true ] in
  Test.same (List.map (fun (f : K.field) -> f.name) fields, List.map fst left) ([ "password_hash" ], [ "name" ]);
  Test.check "a column that isn't there" (Test.contains (refused (fun () -> fields_of ~named:[ ("nmae", "string") ] [ col "name" "TEXT" ])) "has no column nmae"))

let () = Test.case "a table that has no id to find a row by" (fun () ->
  List.iter (fun cols -> Test.check "refused" (Test.contains (refused (fun () -> K.of_table "things" cols)) "The table things has no column id INTEGER PRIMARY KEY"))
    [ []; [ col "name" "TEXT" ]; [ col "id" "TEXT" ~pk:true ]; [ col "id" "INTEGER" ]; [ col "id" "INT" ~pk:true ]; [ id; col "shop" "INTEGER" ~pk:true ]; [ col "code" "INTEGER" ~pk:true ] ];
  Test.same (fst (K.of_table "things" [ col "ID" "integer" ~pk:true ])) [])

let () = Test.case "the table that a model means" (fun () ->
  Test.same (List.map (fun m -> K.existing_table [ "posts"; "post"; "odd"; "Users"; "city"; "boxes"; "Big Box"; "order_item" ] m) [ "post"; "Post"; "posts"; "odd"; "Odds"; "user"; "Cities"; "city"; "OrderItem"; "order_items"; "big box"; "none"; "" ])
    [ Some "post"; Some "post"; Some "posts"; Some "odd"; Some "odd"; Some "users"; Some "city"; Some "city"; Some "order_item"; Some "order_item"; None; None; None ])

let () = Test.case "what a field becomes in the page" (fun () ->
  Test.same (List.map K.ml_type [ "int"; "float"; "bool"; "date"; "email"; "text" ]) [ "int"; "float"; "bool"; "string"; "string"; "string" ];
  Test.same (List.map K.sql_type [ "int"; "bool"; "float"; "string" ]) [ "INTEGER NOT NULL DEFAULT 0"; "INTEGER NOT NULL DEFAULT 0"; "REAL NOT NULL DEFAULT 0"; "TEXT NOT NULL DEFAULT ''" ];
  Test.same (List.map (fun k -> List.length (K.rules (K.new_field ("f", k)))) [ "string"; "text"; "email"; "date"; "int"; "float"; "bool" ]) [ 1; 1; 1; 1; 1; 1; 0 ];
  Test.same_text (K.in_comment "a *) \"{|\n'") "a _) __|__")

let () = Test.case "what a page that is written again keeps, and names that can't stand in a comment" (fun () ->
  let file = Filename.temp_file "lyn-crud" ".lyno" in
  Fun.protect ~finally:(fun () -> Sys.remove file) (fun () ->
      let kept text = Out_channel.with_open_bin file (fun oc -> output_string oc text); K.kept_making file in
      let made = "let () =\n  Sql.migrate\n    [ \"a\" ]" in
      Test.same (List.map kept [ "(* x *)\n\n" ^ made ^ "\n\ntype a = int"; made; "type a = int"; "" ]) [ made; ""; ""; "" ]);
  Test.same (K.kept_making "no-such-file") "";
  Test.same_text (K.in_comment "a*b\"c'd{e\nf\rg h") "a_b_c_d_e_f_g h")

let () = Test.case "what has to be filled in, by the columns of a table that is there" (fun () ->
  let made cols = let fields, left = fields_of cols in K.page ~file:"ui/pages/types.lyno" ~table:"types" ~component:"TypesPage" ~fields ~virtual_:false ~access:Everybody ~made:"" ~left in
  let text = made [ col "size" "INTEGER"; col "count" "INTEGER" ~default:"0"; col "note" "TEXT" ~null:true ] in
  List.iter (fun part -> Test.check part (Test.contains text part))
    [ (* one without a default is needed; one with a default, or that may be NULL, isn't *)
      "(\"Size\", is_whole (field \"size\"))"; "(\"Count\", match field \"count\" with \"\" -> None | v -> is_whole v)"; "note : string option";
      (* a word of OCaml's isn't the name of a row *)
      "type type_row = {" ])
