# Validation

```ocaml
(* ui/pages/member.lyno *)
[@server] [@public]
let save_member name email age plan =
  Validate.need
    [ ("Name", Validate.required name);
      ("Name", Validate.at_most 40 name);
      ("E-mail", Validate.email email);
      ("Age", Validate.between 18 120 age);
      ("Plan", Validate.one_of [ "free"; "paid" ] plan) ];
  "Saved"

[@route "GET", "/member"]
let MemberPage () =
  let said = state "" in
  let send e =
    Event.prevent e;
    let age = Option.value ~default:0 (int_of_string_opt (Event.field e "age")) in
    try said := save_member (Event.field e "name") (Event.field e "email") age "free" with Refused why -> said := why
  in
  <form onSubmit={send}>
    <input name="name" /><input name="email" /><input name="age" type="number" /><button>Save</button>
    <p role="alert">{said}</p>
  </form>
```

`Validate.need` refuses with the first thing that is wrong: `Age: From 18 to 120`.

| | |
|---|---|
| `Validate.required s` | not empty |
| `Validate.at_least 8 s`, `Validate.at_most 40 s` | letters, not bytes |
| `Validate.between 1 20 n` | `int` or `float` |
| `Validate.email s` | an address |
| `Validate.one_of [ "a"; "b" ] s` | one of a list |
| `Validate.date s` | `2026-12-31`, and a day that exists |
| `Validate.all [ rule; rule ] s` | the first rule that isn't met |

Each gives `Some "what is wrong"` or `None`, so a rule of your own is a function like that.

## All errors, beside their fields

```ocaml
(* ui/pages/signup.lyno *)
let code s = if String.length s = 6 && String.for_all (fun c -> c >= '0' && c <= '9') s then None else Some "Six digits"

[@server] [@public]
let check_signup email password number =
  Validate.errors
    [ ("email", Validate.email email);
      ("password", Validate.all [ Validate.required; Validate.at_least 8 ] password);
      ("number", code number) ]

[@route "GET", "/signup"]
let SignupPage () =
  let wrong = state ([] : (string * string) list) in
  let send e = Event.prevent e; wrong := check_signup (Event.field e "email") (Event.field e "password") (Event.field e "number") in
  let field name = <label>{name} <input name={name} /><small>{Option.value ~default:"" (List.assoc_opt name !wrong)}</small></label> in
  <form onSubmit={send}>{field "email"}{field "password"}{field "number"}<button>Send</button></form>
```

`required` and `type="email"` in the HTML help the visitor; only what the server checks is sure.
