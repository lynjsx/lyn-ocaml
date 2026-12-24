# Every function

`(...)` is the empty argument `()`. `?name` may be left out. What works in the browser too stands in
[What works in the browser](browser-code.md).

## Without a module

| | |
|---|---|
| `state x` | a value that the browser may change: [Components](components.md) |
| `context "name" x` | the same, shared: [Context](context.md) |
| `live "channel" (f x)` | an answer of the server that stays fresh: [Live values](live.md) |
| `call ?later (fun () -> f x)` | asks when the page opens: gives `data`, `error`, `loading`, `progress`, `code`, `run` |
| `refuse "why"` | stops, and the visitor reads why; `Refused why` catches it |
| `allowed "x"`, `has_role "x"` | [Permissions](auth.md) |
| `classes [ ("on", true) ]` | a text for `class` |
| `contains text part` | a bool |
| `url_encode s` | for a part of an address |

## Annotations

| | |
|---|---|
| `[@route "GET", "/teas/:id"]` | a [page](pages.md) |
| `[@endpoint "POST", "/api/teas", cross_site=true]` | an [endpoint](endpoints.md) |
| `[@server]` | a [server function](server-functions.md) |
| `[@public]`, `[@auth]`, `[@permission "x"]`, `[@role "x"]` | who may |
| `[@rate_limit 10, 60]` | how often: times, seconds |
| `[@job queue="mail", tries=5]`, `[@schedule "0 3 * * *"]` | [Jobs and schedules](queue-and-schedule.md) |
| `[@admin group="Shop", title="Stock", kind="action", view="table", order=1]` | [Admin pages](admin.md) |

## Page

| | |
|---|---|
| `Page.title s`, `Page.description s`, `Page.meta name s` | of the page |
| `Page.status 503` | its status |
| `Page.redirect "/x"` | go elsewhere on this site |
| `Page.not_found ()` | the 404 page |

## Request

| | |
|---|---|
| `Request.path ()`, `Request.meth ()`, `Request.ip ()`, `Request.body ()` | a text |
| `Request.query name`, `Request.form name`, `Request.header name` | an option |
| `Request.forms name` | all values of a name |
| `Request.file name` | an option: `{ name; kind; bytes }` |
| `Request.json ()` | the body as `Json.t` |

## Response

| | |
|---|---|
| `Response.text ?status s`, `Response.html ?status s`, `Response.json ?status j` | an answer |
| `Response.empty 204` | without a body |
| `Response.download ~name ?kind bytes` | a file to save |
| `Response.csv ~name rows` | rows of texts |
| `Response.redirect ?status "/x"`, `Response.redirect_away ?status "https://..."` | on this site; to another |
| `Response.with_header name s r` | one more header |

## Sql

| | |
|---|---|
| `Sql.migrate [ (name, sql) ]`, `Sql.seed name f` | tables; first data |
| `Sql.all sql values f`, `Sql.one sql values f` | rows; the first one |
| `Sql.run sql values`, `Sql.insert sql values`, `Sql.count sql values` | rows changed; the new id; a number |
| `Sql.transaction f`, `Sql.after_commit f` | all or nothing; once it is saved |
| `Sql.int r c`, `Sql.float r c`, `Sql.text r c`, `Sql.bool r c`, `Sql.opt read r c` | a column |
| `Sql.null f x` | an option as a value |
| `Sql.batch sql` | several statements, without values |
| `Sql.tables ()` | names |

## Auth

| | |
|---|---|
| `Auth.users f` | how a user is found by id |
| `Auth.accounts f` | the accounts Studio and the Admin Console list (without it, a `users` table's) |
| `Auth.permissions_of user` | every permission a user has: their own, their role's, the database's |
| `Auth.user ~id ~name ?email ~role ?permissions ()` | a user |
| `Auth.hash password`, `Auth.check password hash_option` | passwords |
| `Auth.login user`, `Auth.logout ()`, `Auth.logout_everywhere id` | sessions |
| `Auth.current ()`, `Auth.need_user ()` | who is there: an option; or 401 |
| `Auth.allowed "x"`, `Auth.need "x"`, `Auth.has_role "x"`, `Auth.may user "x"` | permissions |
| `Auth.make_token ~name ?days id`, `Auth.drop_tokens ~name id` | tokens for programs |

## Validate

| | |
|---|---|
| `Validate.need rules`, `Validate.errors rules`, `Validate.all rules x` | refuse; a list; the first that isn't met |
| `Validate.required s`, `Validate.at_least n s`, `Validate.at_most n s` | texts |
| `Validate.between a b n`, `Validate.one_of l s`, `Validate.email s`, `Validate.date s` | |

## Json

| | |
|---|---|
| `Json.obj`, `Json.arr`, `Json.str`, `Json.int`, `Json.int64`, `Json.float`, `Json.bool`, `Json.Null` | make it |
| `Json.parse s`, `Json.to_string j` | read; write |
| `Json.get j key`, `Json.set j key x` | an option; a new object |
| `Json.get_string ?default j key` and `Json.get_int`, `Json.get_int64`, `Json.get_float`, `Json.get_bool`, `Json.get_array` | with a value for when it is missing |
| `Json.as_string j` and `Json.as_int`, `Json.as_int64`, `Json.as_float`, `Json.as_bool`, `Json.as_array`, `Json.as_object` | an option |

## Queue

| | |
|---|---|
| `Queue.push ?after (f_job x)` | the job's number |
| `Queue.find id`, `Queue.recent n` | an option; a list: `id job status tried error progress note` (`error`: what `refuse` said, else "The job failed") |
| `Queue.progress percent note`, `Queue.current ()` | in a job: how far; its number |
| `Queue.retry id` | a failed one again |
| `Queue.work ()` | in tests: does all that is due |

## Live, Mail, Cache, Storage

| | |
|---|---|
| `Live.send "channel"` | it changed |
| `Mail.send ~to_ ?from ~subject ?html text`, `Mail.is_address s` | |
| `Mail.sent ()` | what development kept |
| `Cache.make ~seconds ?most ?name ()`, `Cache.get c k f`, `Cache.find c k`, `Cache.put c k v`, `Cache.forget c k`, `Cache.clear c` | [Cache](cache.md) |
| `Storage.save ?folder upload`, `Storage.put key bytes`, `Storage.get key`, `Storage.delete key`, `Storage.url ?minutes key` | [Storing files](storage.md) |

## Admin

| | |
|---|---|
| `Admin.stats [ (name, value) ]`, `Admin.table columns rows`, `Admin.chart [ (name, float) ]`, `Admin.text s` | what a panel shows |
| `Admin.detail [ (name, value) ]`, `Admin.json j` | one record; any JSON |
| `Admin.done_ s` | what an action did |
| `Admin.csv text` | the rows of a CSV text, as `(column, value)` lists |
| `Admin.group name ?icon ?order ?description ()` | how a tab of the console looks |
| `Admin.register id ~group ~title ?view ?description ?icon ?confirm ?columns ?order ?permission ?role ?params run` | a panel made in code |
| `Admin.protect f`, `Admin.authenticate f`, `Admin.allow_hosts names` | [who gets in](admin.md#who-gets-in) |

## Middleware, Mesh

| | |
|---|---|
| `Middleware.use ?name f` | [runs around every request](studio.md#middleware): `f next r` |
| `Mesh.register name url ?prefixes ?timeout ?retries ()` | [server functions of another app](studio.md#services) |

## Config, Log, Crypto

| | |
|---|---|
| `Config.get name`, `Config.string ?default name`, `Config.int ~default name` | [Settings](configuration.md) |
| `Config.production ()` | a bool |
| `Log.info "%d teas" n`, `Log.warn`, `Log.error` | to standard error |
| `Crypto.random_token ()`, `Crypto.random_hex bytes`, `Crypto.random_bytes n` | nobody can guess them |
| `Crypto.sha256_hex s`, `Crypto.hmac_sha256_hex ~key s`, `Crypto.constant_time_eq a b` | hashes; compare secrets with the last one |
| `Crypto.sign_token ~secret s`, `Crypto.verify_token ~secret s` | a text with a signature |
| `Crypto.base64url_encode s`, `Crypto.base64url_decode s`, `Crypto.hex_encode s`, `Crypto.hex_decode s` | |

## In the browser

`Browser.navigate`, `Browser.load`, `Browser.reload`, `Browser.refresh`, `Browser.confirm`, `Browser.alert`, `Browser.focus`, `Browser.copy`, `Browser.after`, `Browser.log`, `Browser.print`, `Browser.today`, `Browser.upload`, `Browser.open_dialog`, `Browser.close_dialog`, `Browser.storage_get`, `Browser.storage_set`,
`Event.value`, `Event.checked`, `Event.key`, `Event.shift`, `Event.ctrl`, `Event.prevent`, `Event.stop`, `Event.field`, `Event.fields`, `Event.reset`, `Event.files`, `Event.set_data`, `Event.data`:
[What works in the browser](browser-code.md#the-page).

## Test

| | |
|---|---|
| `Test.case name f` | a test |
| `Test.check what ok`, `Test.same a b`, `Test.same_text a b`, `Test.refused f`, `Test.contains text part` | |
| `Test.get path`, `Test.post path fields`, `Test.as_user user f`, `Test.inside f` | requests |
| `Test.send ?headers ?body method path` | any other request |
