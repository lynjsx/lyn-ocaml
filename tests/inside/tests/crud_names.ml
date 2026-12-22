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

let () = Test.case "the fields of a table that is there, by their SQL types" (fun () ->
  let col name ty = Json.Obj [ ("name", Str name); ("type", Str ty) ] in
  Test.same
    (K.of_columns
       [ col "id" "INTEGER"; col "title" "VARCHAR(80)"; col "qty" "int"; col "is_on" "BOOLEAN"; col "price" "DECIMAL(10,2)"; col "w" "double precision"; col "r" "REAL"; col "f" "FLOAT";
         col "n" "NUMERIC"; col "due" "DATETIME"; col "email" "TEXT"; col "Bad Name" "TEXT"; col "x" ""; Json.Obj [ ("name", Str "nameless_type") ] ])
    [ ("title", "string"); ("qty", "int"); ("is_on", "bool"); ("price", "float"); ("w", "float"); ("r", "float"); ("f", "float"); ("n", "float"); ("due", "date"); ("email", "email"); ("x", "string");
      ("nameless_type", "string") ])

let () = Test.case "what a field becomes in the page" (fun () ->
  Test.same (List.map K.ml_type [ "int"; "float"; "bool"; "date"; "email"; "text" ]) [ "int"; "float"; "bool"; "string"; "string"; "string" ];
  Test.same (List.map K.sql_type [ "int"; "bool"; "float"; "string" ]) [ "INTEGER NOT NULL DEFAULT 0"; "INTEGER NOT NULL DEFAULT 0"; "REAL NOT NULL DEFAULT 0"; "TEXT NOT NULL DEFAULT ''" ];
  Test.same (List.map (fun k -> List.length (K.rules ("f", k))) [ "string"; "text"; "email"; "date"; "int"; "float"; "bool" ]) [ 1; 1; 1; 1; 1; 1; 0 ])
