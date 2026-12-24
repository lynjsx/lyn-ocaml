(* Which column each value of a statement belongs to (lib/sql_columns.ml): the profiler hides by it. The cases are
   lyn-php's (tests/ProfilerTest.php), those of other databases too: what isn't SQLite's is read all the same. *)

module C = Lyn.Sql_columns

let marks sql = List.length (String.split_on_char '?' sql) - 1

(* the columns of each value, joined; lyn-php's order inside one value isn't ours *)
let told sql = match (try C.read sql with C.Too_much -> None) with
  | None -> "nothing"
  | Some l -> String.concat " " (List.map (fun c -> String.concat "+" (List.sort compare c)) (Array.to_list l))
let sorted want = String.concat " " (List.map (fun c -> String.concat "+" (List.sort compare (String.split_on_char '+' c))) (String.split_on_char ' ' want))
let is (sql, want) = Test.check (Printf.sprintf "%s: %S, not %S" sql (told sql) (sorted want)) (told sql = sorted want)

let cases =
  [
    ({q|INSERT INTO t (a, secret, b) VALUES (1, ?, ?)|q}, {q|secret b|q});
    ({q|INSERT INTO t (a, secret, b) VALUES ('x, (?', ?, NULL), (?, 'it''s', ?)|q}, {q|secret a b|q});
    ({q|INSERT INTO t (a, secret, b) VALUES (COALESCE(?, 1, 2), LOWER(?), ?)|q}, {q|a secret b|q});
    ({q|INSERT INTO t (a, b, secret) VALUES (?, -1.5e3, ?),(?,?,?)|q}, {q|a secret a b secret|q});
    ({q|INSERT INTO t (a, secret) VALUES (/* , ? */ 1, -- , ?
 ?)|q}, {q|secret|q});
    ({q|INSERT INTO t (a, tags, secret) VALUES (1, ARRAY[?, ?], ?)|q}, {q|tags tags secret|q});
    ({q|INSERT INTO t (a, secret) VALUES (CASE WHEN ? THEN 1 ELSE 2 END, ?)|q}, {q|a secret|q});
    ({q|INSERT INTO t (a, owner) VALUES (?, (SELECT id FROM u WHERE token = ?))|q}, {q|a owner+token|q});
    ({q|INSERT INTO "my db"."my (t)" ("a, b", "secret"" (x)") VALUES (1, ?)|q}, {q|secret" (x)|q});
    ({q|INSERT INTO `s`.`t` (`a`, `VALUES`, `secret`) VALUES (1, 2, ?)|q}, {q|secret|q});
    ({q|INSERT INTO [dbo].[my t] ([a], [secret (x)]) OUTPUT inserted.id VALUES (1, ?)|q}, {q|secret (x)|q});
    ({q|insert
 into	t(a,secret)values(1,?)|q}, {q|secret|q});
    ({q|INSERT INTO t ("ключ", пароль) VALUES (1, ?)|q}, {q|пароль|q});
    ({q|INSERT OR REPLACE INTO t (a, secret) VALUES (1, ?)|q}, {q|secret|q});
    ({q|INSERT IGNORE INTO t (a, secret) VALUE (1, ?)|q}, {q|secret|q});
    ({q|REPLACE INTO t (a, secret) VALUES (1, ?)|q}, {q|secret|q});
    ({q|INSERT INTO t AS x (a, secret) OVERRIDING SYSTEM VALUE VALUES (1, ?)|q}, {q|secret|q});
    ({q|INSERT INTO t (a, secret) VALUES (1, ?) ON CONFLICT (a) DO UPDATE SET b = ?, secret = excluded.secret, c = ? RETURNING id|q}, {q|secret b c|q});
    ({q|INSERT INTO t (a, secret) VALUES (1, ?) ON DUPLICATE KEY UPDATE a = VALUES(a), secret = ?, b = ?|q}, {q|secret secret b|q});
    ({q|INSERT INTO t SET a = ?, secret = ?|q}, {q|a secret|q});
    ({q|INSERT INTO t (a, secret, b) SELECT 1, ?, ? FROM u WHERE id = ? UNION ALL SELECT ?, ?, 3|q}, {q|secret b id a secret|q});
    ({q|INSERT INTO t (a, secret) (SELECT 1, ? FROM u WHERE id = ?)|q}, {q|secret id|q});
    ({q|WITH u AS (SELECT id FROM v WHERE n = ?) INSERT INTO t (a, secret) SELECT id, ? FROM u|q}, {q|n secret|q});
    ({q|INSERT INTO t (a, secret) WITH u AS (SELECT 1 WHERE n = ?) SELECT 1, ? FROM u|q}, {q|n secret|q});
    ({q|INSERT INTO a (x, y) VALUES (?, ?); UPDATE b SET z = ?|q}, {q|x y z|q});
    ({q|INSERT INTO t DEFAULT VALUES|q}, {q||q});
    ({q|INSERT INTO t VALUES (1, ?, ?)|q}, {q|? ?|q});
    ({q|INSERT INTO t SELECT ?, ? FROM u WHERE id = ?|q}, {q|? ? id|q});
    ({q|INSERT INTO t (a) VALUES (?, ?)|q}, {q|a ?|q});
    ({q|INSERT INTO t|q}, {q||q});
    ({q|INSERT|q}, {q||q});
    ({q|MERGE INTO t USING (SELECT ? AS [a], ? AS [secret]) AS [s] ON (t.a = s.a) WHEN NOT MATCHED THEN INSERT ([a], [secret]) VALUES ([s].[a], ?);|q}, {q|a secret secret|q});
    ({q|MERGE INTO t USING (VALUES (1, ?, ?), (?, ?, ?)) AS s (a, secret, b) ON t.a = s.a|q}, {q|secret b a secret b|q});
    ({q|SELECT * FROM (VALUES (?, ?)) v|q}, {q|? ?|q});
    ({q|SELECT * FROM (VALUES ROW(?, 1), ROW(2, ?)) AS v (a, secret)|q}, {q|a+? secret+?|q});
    ({q|SELECT * FROM t WHERE a = 1 AND "t"."secret" = ? OR b <> ? LIMIT ? OFFSET ?|q}, {q|secret b  |q});
    ({q|SELECT * FROM t WHERE secret IN (?, ?) AND b NOT IN (?) AND c NOT LIKE ? AND ? < d|q}, {q|secret secret b c d|q});
    ({q|SELECT * FROM t WHERE secret BETWEEN ? AND ? AND ? = b|q}, {q|secret secret b|q});
    ({q|UPDATE t SET a = a + ?, secret = COALESCE(?, secret), b = CASE WHEN c = ? THEN ? ELSE b END WHERE LOWER(d) = ?|q}, {q|a secret b+c b d|q});
    ({q|UPDATE t SET a = REPLACE(a, ?, ?), b = INSERT(b, 1, 2, ?), secret = ?|q}, {q|a a b secret|q});
    ({q|SELECT * FROM t WHERE LOWER(?) = secret|q}, {q|secret|q});
    ({q|SELECT * FROM t WHERE CAST(? AS TEXT) = secret|q}, {q|secret+TEXT|q});
    ({q|SELECT * FROM t WHERE (secret, a) = (?, ?) AND b = ?|q}, {q|secret+a secret+a b|q});
    ({q|SELECT * FROM t WHERE (a, secret) IN ((?, ?), (?, ?))|q}, {q|a+secret a+secret a+secret a+secret|q});
    ({q|UPDATE t SET (secret, a) = ROW(?, ?), b = ?|q}, {q|secret+a secret+a b|q});
    ({q|SELECT * FROM t WHERE COALESCE(secret, '') = ? AND ? = COALESCE(b, secret, 'x')|q}, {q|secret b+secret|q});
    ({q|SELECT * FROM t WHERE ? = LOWER(t.secret) OR ? = b|q}, {q|secret b|q});
    ({q|SELECT * FROM t WHERE secret || a = ? AND ? IN (b, secret)|q}, {q|secret+a b+secret|q});
    ({q|SELECT * FROM t WHERE (a = ? OR secret = ?) AND NOT (secret = 1 AND a = 2) AND b = ?|q}, {q|a secret b|q});
    ({q|SELECT * FROM t WHERE secret IS NOT DISTINCT FROM ? AND SUBSTRING(secret FROM ? FOR 2) = b|q}, {q|secret b+secret|q});
    ({q|SELECT * FROM t WHERE ? = (SELECT secret FROM u WHERE id = ? LIMIT 1) AND a = ?::text|q}, {q|secret id a|q});
    ({q|SELECT * FROM t WHERE (SELECT secret FROM u) = ? AND a = ?|q}, {q|secret a|q});
    ({q|INSERT INTO [t] ([a [b], [secret]) VALUES ([1, ?], ?)|q}, {q|a [b secret|q});
    ({q|SELECT ARRAY[?], b FROM t WHERE secret && ARRAY[?] AND ARRAY[?, 1] = a AND secret = ANY(ARRAY[?])|q}, {q| secret a secret|q});
    ({q|UPDATE t SET a = ARRAY[?], secret = ARRAY[b, ?]|q}, {q|a secret+b|q});
    ({q|SELECT * FROM t WHERE CASE secret WHEN ? THEN 1 WHEN ? THEN ? ELSE ? END = b|q}, {q|b+secret b+secret b b|q});
    ({q|SELECT * FROM t WHERE CASE ? WHEN 1 THEN 2 WHEN secret THEN a END = b|q}, {q|b+secret|q});
    ({q|SELECT CASE WHEN secret = ? AND c = ? THEN b WHEN c = ? THEN ? END, CASE a WHEN 1 THEN 2 WHEN ? END FROM t|q}, {q|secret c c  a|q});
    ({q|INSERT INTO t (a, secret) SELECT ?, ? UNION SELECT ?, ? INTERSECT SELECT ?, ?|q}, {q|a secret a secret a secret|q});
    ({q|INSERT INTO t (a, secret) (SELECT ?, ?) UNION ALL ((SELECT ?, ?)) ORDER BY 1 LIMIT ?|q}, {q|a secret a secret |q});
    ({q|INSERT INTO t (a, secret) SELECT u.*, ? FROM u|q}, {q|?|q});
    ({q|INSERT INTO t (a, secret) SELECT 1, 2 * ? FROM u ON CONFLICT (a) DO UPDATE SET b = ?|q}, {q|secret b|q});
    (* a value is stored in the column, also when the column is named in the same bracket or CASE *)
    ({q|INSERT INTO t (a, secret) SELECT 1, CASE WHEN b = ? THEN secret ELSE ? END FROM u|q}, {q|b+secret secret|q});
    ({q|INSERT INTO t (secret) VALUES (?), (CASE WHEN ? < ? THEN secret WHEN ? <> 1 THEN secret END)|q}, {q|secret secret secret secret|q});
    ({q|INSERT INTO t (id, a) VALUES (?, ?), ((? <> id OR ? = b), CASE c WHEN ? THEN a ELSE ? END)|q}, {q|id a id id+b a+c a|q});
    ({q|INSERT INTO t (a, secret) (VALUES (?, ?))|q}, {q|a secret|q});
    ({q|INSERT INTO t (a, secret) WITH u AS (SELECT ? AS x, ? AS y WHERE n = ?), v AS (SELECT 1) SELECT x, ? FROM u|q}, {q|?+x ?+y n secret|q});
    ({q|INSERT INTO t (a, secret) WITH u (x, secret) AS (VALUES (?, 1)) VALUES (?, ?)|q}, {q|x+secret+? a secret|q});
    ({q|UPDATE t SET secret = v.x FROM (SELECT ? AS x FROM w WHERE n = ?) v WHERE t.id = ?|q}, {q|?+x n id|q});
    ({q|SELECT COUNT(*) FROM (SELECT * FROM t WHERE a = ? AND secret = ?) AS s JOIN unnest(?) AS token ON b = ?|q}, {q|a secret token+? b|q});
    ({q|WITH secrets AS (INSERT INTO t (a, secret) VALUES (?, ?) RETURNING id), d AS (UPDATE t SET a = ?, secret = ? WHERE b = ?) SELECT 1|q}, {q|a secret a secret b|q});
    ({q|MERGE INTO t USING (SELECT 1 AS b, ?) AS s ON (t.a = s.a) WHEN MATCHED THEN UPDATE SET c = ?|q}, {q|? c|q});
    ({q|SELECT * FROM t WHERE data->>'secret' = ? AND data->>'a' = ? AND b = 'secret'|q}, {q|data+secret data|q});
    ({q|UPDATE t SET data = json_set(data, '$.secret', ?), b = ? WHERE kind = 'secret' AND c = ?|q}, {q|data+$.secret b c|q});
    ({q|SELECT set_secret(?, ?), LOWER(?)|q}, {q|set_secret set_secret |q});
    ({q|WITH u AS (SELECT LOWER(secret) AS s, b AS c FROM t AS b) SELECT * FROM u WHERE s = ? AND C = ?|q}, {q|s+secret C+b|q});
    ({q|SELECT x AS y, CAST(b AS y) FROM (SELECT secret AS X FROM t) AS u WHERE y = ? AND b = ?|q}, {q|y+x+secret b|q});
    ({q|SELECT 1 FROM t WHERE (SELECT * FROM u) = ? AND a = ?|q}, {q|? a|q});
    ({q|SELECT 1 FROM (SELECT (SELECT * FROM u) = ? AS b FROM t) AS s WHERE a = ?|q}, {q|?+b a|q});
    ({q|SELECT 1 FROM (SELECT (SELECT * FROM u WHERE ? = 'x') FROM t) AS s WHERE a = ?|q}, {q|? a|q});
    ({q|SELECT 1 FROM t WHERE ? IN (SELECT u.* FROM u) AND ? = (SELECT COUNT(*) FROM u)|q}, {q|? |q});
    ({q|SELECT 1 FROM t WHERE ? IN (SELECT a, * FROM u) OR ? IN (SELECT DISTINCT * FROM u) OR ? IN (TABLE u) OR 2 * ? = b|q}, {q|a+? ? ?+TABLE+u b|q});
    ({q|UPDATE t SET secret = u.s FROM unnest(?, ?) AS u (id, s) WHERE t.id = u.id AND b = ?|q}, {q|id+s+? id+s+? b|q});
    ({q|SELECT * FROM login(?, LOWER(?)) WHERE a = ?|q}, {q|? ? a|q});
    ({q|SELECT 1 FROM t WHERE a$b = ? AND (SELECT ALL * FROM u) = ?|q}, {q|a$b ?|q});
    ({q|SELECT 1 FROM t WHERE a = ARRAY[] || ? AND [b c] = ?|q}, {q|a b c|q});
    ({q|INSERT INTO t (a, b) VALUES (a = ?, b)|q}, {q|a|q});
    ({q|WITH u AS (SELECT ?) INSERT INTO t (a, b|q}, {q|?|q});
    (* where no value can stand *)
    ({q|INSERT INTO t (a, secret) ? VALUES (1, ?)|q}, {q|? secret|q});
    ({q|SELECT 1 WHERE b = ?1; INSERT INTO t (a, secret) ?1 VALUES (1, ?)|q}, {q|b+? secret|q});
    ({q|INSERT INTO t (a, , secret) VALUES (?, ?, ?)|q}, {q|a ? secret|q});
    ({q|SELECT 1 WHERE a = (WITH u AS (SELECT 1 WHERE secret = ?) SELECT 1) AND b = ?|q}, {q|secret b|q}); ]

let () = Test.case "the columns of placeholders" (fun () ->
  List.iter is cases;
  is ("SELECT 1 WHERE " ^ String.concat " || " (List.init 60 (fun i -> Printf.sprintf "c%d" (i + 1))) ^ " = ?", String.concat "+" (List.init 50 (fun i -> Printf.sprintf "c%d" (i + 1))) ^ "+?");
  (* a sign that is only SQLite's: ' is doubled and never escaped *)
  is ({q|UPDATE t SET a = 'x\', secret = ?|q}, "secret");
  is ({q|SELECT 'it''s ?' = a, "a""?" = ? FROM t WHERE b ISNULL AND c = ?|q}, {q|a"? c|q});
  is ({q|SELECT 1 FROM t WHERE b IS ? /* ? ' */ -- ? '|q}, "b");
  is ("SELECT '" ^ String.concat "" (List.init 40 (fun _ -> "secret")) ^ "' || ?", ""))

let () = Test.case "a name in brackets is one up to 512 characters" (fun () ->
  let of_ n = (C.of_values ("UPDATE t SET [" ^ String.make n 'n' ^ "] = ?") 1).(0) in
  Test.same (of_ 512, List.mem "?" (of_ 513), List.exists (fun c -> String.length c > 512) (of_ 513)) ([ String.make 512 'n' ], true, false))

let () = Test.case "the name of a secret is kept, however many others there are: a number is hidden only by it" (fun () ->
  let names n = String.concat " + " (List.init n (fun i -> Printf.sprintf "c%d" i)) in
  let k = "SELECT " ^ String.concat ", " (List.init 60 (fun i -> Printf.sprintf "c%d AS k" i)) in
  let has name sql = let l = (C.of_values sql 1).(0) in Test.check (Printf.sprintf "%s in: %s" name (String.concat " " l)) (List.mem name l && List.length l <= 53) in
  List.iter (has "token")
    [ "SELECT 1 WHERE " ^ names 60 ^ " + token = ?"; "SELECT 1 WHERE " ^ names 60 ^ " + token + secret + ssn = ?"; "SELECT 1 WHERE " ^ names 49 ^ " + token = ?"; "SELECT 1 WHERE " ^ names 50 ^ " + token = ?";
      k ^ " WHERE k + token = ?"; k ^ ", token AS k WHERE k = ?"; k ^ ", token AS t WHERE k + t = ?"; k ^ " WHERE k = ?1 OR token = ?1"; "SELECT 1 WHERE " ^ names 60 ^ " = (token + (?))"; "SELECT 1 WHERE token = (" ^ names 60 ^ " + (?))" ];
  (* and that some aren't told is said too *)
  List.iter (has "?") [ "SELECT 1 WHERE " ^ names 60 ^ " + token = ?"; k ^ " WHERE k + token = ?"; "SELECT 1 WHERE " ^ names 51 ^ " = ?" ];
  Test.check "50 are all told" (not (List.mem "?" (C.of_values ("SELECT 1 WHERE " ^ names 50 ^ " = ?") 1).(0)));
  let l = (C.of_values (k ^ " WHERE k = ?") 1).(0) in
  Test.same (List.length l >= 50, List.mem "k" l, List.mem "?" l, List.for_all (fun n -> n = "k" || n = "?" || n.[0] = 'c') l) (true, true, true, true))

let () = Test.case "one value in more places than are kept" (fun () ->
  match C.of_values ("SELECT 1 WHERE " ^ String.concat " OR " (List.init 70 (fun i -> Printf.sprintf "c%d = ?1" i))) 1 with
  | [| l |] -> Test.same (List.length l, List.mem "?" l) (51, true)
  | _ -> raise (Test.Wrong "one value"))

let () = Test.case "words and brackets where they can't be: nothing is told" (fun () ->
  List.iter (fun sql -> Test.check (sql ^ ": " ^ told sql) (told sql = "nothing"))
    [ ")) ] END , ? ("; "SELECT CASE a ? THEN 1 SELECT ? ; ELSE 3 END"; "CASE 0 ? ELSE UPDATE THEN USING (THEN"; "SELECT CASE a WHEN 1 THEN ? SELECT ? END"; "SELECT CASE a WHEN ? THEN 1 FROM t";
      "CASE [ ? ] THEN INSERT INSERT t (a) THEN"; "SELECT 1 WHERE a = ?) OR b = ?"; "SELECT 1 WHERE a = (? ; b = ?"; "INSERT INTO t (a, b) VALUES (?, ?"; "INSERT INTO t (a, b) VALUES (? ; ?)"; "SELECT (CASE WHEN a = ?) FROM t" ])

let () = Test.case "numbers and names count, not the order in the text" (fun () ->
  List.iter is
    [ ("INSERT INTO t (a, secret) VALUES (?2, ?1)", "secret a"); ("INSERT INTO t (a, secret) VALUES (?2, ?)", "? a secret"); ("SELECT 1 WHERE a = ?1 AND secret = ?1 AND b = ?2", "a+secret b");
      ("SELECT 1 WHERE a = ?3", "? ? a"); ("INSERT INTO t (a, secret) VALUES (:v, ?) ON CONFLICT DO UPDATE SET n = :v", "a+n secret"); ("UPDATE t SET a = @x, secret = $y, b = :x WHERE c = @x", "a+c secret b");
      ("UPDATE t SET a = :a, b = ?, secret = :a", "a+secret b"); ("SELECT 1 WHERE secret = ?1 OR ?1 = b OR c = ?", "b+secret c") ];
  (* a number no statement has *)
  Test.same (told "SELECT ?0") "nothing";
  Test.same (told "SELECT ?99999999") "nothing";
  Test.same (told "SELECT ?99999999999999999999") "nothing")

let () = Test.case "when unsure, nothing is told" (fun () ->
  (* another number of values than the statement has *)
  Test.same (C.of_values "SELECT 1 WHERE a = ?" 3) [| [ "?" ]; [ "?" ]; [ "?" ] |];
  Test.same (C.of_values "SELECT 1 WHERE a = ?" 1) [| [ "a" ] |];
  List.iter (fun sql -> Test.same (C.of_values sql 1) [| [ "?" ] |])
    [ "SELECT 1 WHERE a = ? AND b = 'x"; "SELECT 1 WHERE \"a = ?"; "SELECT 1 WHERE `a = ?"; "SELECT (SELECT * FROM t) = ?"; "SELECT (SELECT t.* FROM t) = ?"; 
      "UPDATE t SET a = '" ^ String.make 200_000 'x' ^ "', secret = ?"; "UPDATE t SET " ^ String.make 600 'a' ^ " = ?"; String.make 600 '(' ^ "a = ?" ];
  Test.check "(TABLE t)" (List.mem "?" (C.of_values "SELECT 1 WHERE (TABLE t) = ?" 1).(0)))

(* The time of the processor: that of the clock depends on what else the computer does. Under make coverage each step
   is noted, so there it is only looked whether they end. *)
let soon what f =
  let t = Sys.time () in
  f ();
  let took = Sys.time () -. t in
  Test.check (Printf.sprintf "%s took %.2f s" what took) (took < 1. || Sys.getenv_opt "BISECT_FILE" <> None)

let () = Test.case "long statements are read in under a second" (fun () ->
  let repeat n s = String.concat "" (List.init n (fun _ -> s)) in
  let length = 190_000 in
  soon "16,383 rows" (fun () ->
      let l = C.of_values ("INSERT INTO t (a, secret) VALUES " ^ repeat 16_382 "(?,?)," ^ "(?,?)") 32_766 in
      Test.same (l.(32_764), l.(32_765)) ([ "a" ], [ "secret" ]));
  List.iter
    (fun (part, start) ->
      let sql = start ^ repeat (length / String.length part) part in
      soon (String.sub (sql ^ String.make 40 ' ') 0 40) (fun () -> ignore (C.of_values sql (marks sql))))
    [ ("(", ""); ("CASE ", ""); ("[x", ""); ("[", ""); ("ARRAY[", "SELECT "); ("? ", ""); ("? a ", ""); (":a", ""); ("INSERT(", ""); ("INSERT(a ", ""); ("REPLACE(a,", ""); ("INSERT INTO t OUTPUT a ", ""); ("$a ", ""); ("(?)", ""); ("a=?1 OR ", "");
      ("VALUES (?),", ""); ("(VALUES (?)) AS s (a) ", ""); ("CASE a WHEN ? END ", ""); ("UNION SELECT ?, ? ", "INSERT INTO t (a, b) SELECT 1, 2 "); ("?,", repeat 490 "a = ("); ("b", repeat 40_000 "? "); ("it''s ", "UPDATE t SET a = '");
      ("/*", ""); ("\"", ""); ("- ", ""); ("a+", "SELECT ? = "); ("k = ?, b AS k, ", "SELECT "); ("'token' = ? OR ", "SELECT ") ];
  soon "many names for one, each time in another expression" (fun () ->
      let sql = "SELECT " ^ String.concat ", " (List.init 60 (fun i -> Printf.sprintf "c%d AS k" i)) ^ " WHERE " ^ String.concat " OR " (List.init 10_000 (fun i -> Printf.sprintf "k + b%d = ?" i)) in
      ignore (C.of_values sql 10_000));
  (* names that stand for many others, around thousands of brackets, or one after the other *)
  let each n f = String.concat "+" (List.init n f) in
  let stands names columns = "SELECT " ^ String.concat ", " (List.concat (List.init names (fun i -> List.init columns (fun j -> Printf.sprintf "c%d AS k%d" ((i * columns) + j) i)))) ^ " WHERE " in
  let all = stands 50 50 and sum = each 50 (Printf.sprintf "k%d") in
  List.iter
    (fun (what, sql, values) ->
      soon what (fun () ->
          let l = C.of_values sql values in
          Test.check (what ^ ": it was read") (List.length l.(values - 1) >= 50)))
    (List.map (fun (what, sql) -> (what, sql, if what = "a value in many" then 1 else marks sql))
    [ ("brackets", all ^ sum ^ " = " ^ each 15_000 (Printf.sprintf "(b%d=?)")); ("short brackets", all ^ sum ^ " = " ^ each 40_000 (fun _ -> "(?)")); ("sums", all ^ String.concat " OR " (List.init 750 (fun i -> Printf.sprintf "%s+b%d = ?" sum i)));
      ("new names", stands 40 49 ^ each 3_000 (Printf.sprintf "k%d AS k%d + (b%d = ?)" 1 2)); ("one after the other", "SELECT " ^ each 60 (Printf.sprintf "c%d") ^ String.concat "" (List.init 20_000 (Printf.sprintf " AS k%d")) ^ " WHERE k5 = ?");
      ("a value in many", "SELECT 1 WHERE " ^ String.concat " OR " (List.init 700 (fun i -> each 50 (fun j -> Printf.sprintf "c%d" (i + j)) ^ Printf.sprintf " + b%d = ?1" i))) ]);
  (* names for names for names …: a statement that would take too long is left, as a longer one is *)
  let chain n = "SELECT " ^ String.concat ", " (List.init n (fun i -> "?" ^ String.concat "" (List.init 51 (fun j -> Printf.sprintf " AS k%d" ((51 * i) + j))))) in
  Test.check "a short one is read" (List.mem "k0" (C.of_values (chain 40) 40).(0));
  Test.check "a long one is left, and it isn't for its length" (String.length (chain 380) < C.longest && match C.read (chain 380) with _ -> false | exception C.Too_much -> true);
  soon "a long one" (fun () -> Test.same (C.of_values (chain 380) 380).(0) [ "?" ]);
  let names = String.concat "," (List.init 20_000 (fun i -> Printf.sprintf "b%d=?" i)) in
  let sql = String.concat "" (List.init 490 (fun i -> Printf.sprintf "a%d = (" i)) ^ names in
  soon "nested names" (fun () -> ignore (C.of_values sql 20_000)))
