# Studio

http://127.0.0.1:8000/_lyn/studio, while `lyno serve` runs:

| | |
|---|---|
| Addresses | pages and endpoints, and who may open them |
| Server functions | what the browser can call, and who may |
| Schedules | with a button that runs one now |
| Tables | the first 100 rows of each |
| Jobs | status and error; failed ones can be tried again |
| Mail | what would have gone out |

It has no password. That is why it is only there in development, only for a browser on the same computer, and not through a
proxy. The built program has no Studio.

Look at **Addresses** and **Server functions** before you put an app online: `public` stands beside everything that
anybody may use.
