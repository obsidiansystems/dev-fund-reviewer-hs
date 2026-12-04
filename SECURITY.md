# Security policy

## Scope

Report a weakness in any part of the bot that holds a credential, runs delivered code or decides what is posted:

- the two workflow templates for the Fund's repository, in `.github/dev-fund-reviewer/workflows/`, and the key of the GitHub App;
- the writer, `src/write/`, the only code that runs with the App's token;
- the model access of the review jobs;
- the test host's service, `src/host/`, and the key the host signs results with;
- a way out of the gVisor sandbox in which delivered code is built and tested, `sandbox/` and `src/milestone/sandbox.ts`;
- prompt injection: text in a delivery report, a delivered repository or a linked page that changes a posted verdict or the board Status.

Out of scope: the code of the projects the bot reviews. Report a weakness there to the project itself.

## How to report

Use GitHub's private vulnerability reporting: on the Security tab of this repository, choose "Report a vulnerability". Do not open a public issue, and do not write to a personal address.

The report opens a private draft advisory that only the reporter and the maintainers see. The maintainers acknowledge the report there and prepare the fix in private. No response time is promised.

## What the bot protects

[docs/threat-model.md](docs/threat-model.md) lists what the bot protects, who could attack it, each attack path with its mitigation, and the risk that is left. Its section [What the SIG should check](docs/threat-model.md#what-the-sig-should-check) is the checklist of the Security SIG's review. It covers the GitHub settings, the workflow files, the bot at the pinned commit and the test host.
