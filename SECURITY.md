# Security policy

## Scope

Please report a weakness in any part of the bot that holds a credential, runs delivered code, or decides what is posted:

- the two workflow templates for the Fund's repository, in `fund/workflows/`, and the key of the GitHub App;
- the writer, `dfreview-write` (the package in `writer/`), which is the only program that runs with the App's token;
- the model access of the review jobs;
- the test host's service, `dfreview-host` (`src/Dfreview/Host/`), and the key the host signs results with;
- a way out of the gVisor sandbox in which delivered code is built and tested (`src/Dfreview/Sandbox/` and `sandbox/`);
- the commands that set up the test host (`src/Dfreview/Host/Admin/`), which run as root;
- prompt injection: text in a delivery report, a delivered repository or a linked page that changes a posted verdict or the board status.

The code of the projects that the bot reviews is out of scope. Report a weakness there to the project itself.

## How to report

Use GitHub's private vulnerability reporting: on the Security tab of this repository, choose "Report a vulnerability". Do not open a public issue, and do not write to a personal address.

The report opens a private draft advisory that only the reporter and the maintainers can see. The maintainers acknowledge the report there and prepare the fix in private. No response time is promised.

## What the bot protects

`docs/threat-model.md` is the threat model for the Security SIG's review: what the bot protects, who could attack it, each attack path with its mitigation and the risk left, and a checklist for the SIG. `docs/design.md` describes the trust boundaries in the design, and `sandbox/README.md` how the test host isolates delivered code.
