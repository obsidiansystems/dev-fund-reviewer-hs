# GitHub's answers about the project board

The bot reads the project board `Dev Fund Milestones` with GraphQL queries. These are the answers that GitHub gave to them in a private test repository with a board of its own, for the token of a GitHub App. The logins, the repository and the ids of the board, its Status field and the item are replaced.

| File | What it answers | Read by |
|---|---|---|
| `project.json` | the writer's query for the board, its Status field and the options of that field | `Board/GitHubSpec` |
| `item.json` | the writer's query for the issue, its item on the board and the changes of its Status | `Board/GitHubSpec` |
| `gate.json` | the champion gate's query for the item's Status and its changes | `Gates/BoardSpec` |

GitHub gives the login of an App's account without `[bot]` here. A change from no Status has an empty `previousStatus`.

`test/fixtures/open-pulls.json` is the answer to the dependency gate's query for the open pull requests and the files they change, read by `Gates/FactsSpec`. The number of files and the type of the change were added by hand when the query began to ask for them.
