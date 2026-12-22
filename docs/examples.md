# Four whole apps

In the folder of Lyn:

```bash
lyno serve examples/site
lyno serve examples/kanban
lyno serve examples/roster
lyno serve examples/coop
```

| | shows |
|---|---|
| `examples/site` | a tea shop: pages, layout, a cart as context, a server function |
| `examples/kanban` | a team's sprint board: dragging, files, jobs with progress, schedules, mail, admin pages |
| `examples/roster` | shifts for a team: rules, requests, payroll as CSV |
| `examples/coop` | a savings cooperative: thirteen pages, four roles, books that balance, endpoints |

The last three have accounts to sign in with on their first page. The tables are filled at the first start; delete
`database/app.sqlite` in the app to start again.

Each has tests: `lyno test examples/coop`. `tests/test_demo_coop.mjs` in the folder of Lyn clicks through it in a browser.

The people, companies and amounts in them are made up.
