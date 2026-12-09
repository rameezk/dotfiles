---
name: agent-browser
description: Drive a real browser with the agent-browser CLI. Use for any task that needs a web page rendered or interacted with - opening sites, clicking, filling forms, scraping rendered data, taking screenshots, checking UI at a viewport, visual regression diffs, or reading console and network errors.
allowed-tools: Bash(agent-browser:*)
---

# agent-browser

Headless Chrome controlled from the shell. The browser stays open between commands, so open a page once and keep working on it. This page is the whole guide: do not run `agent-browser skills get ...` unless a command here fails and `agent-browser <command> --help` does not explain why.

## Workflow

1. `agent-browser set viewport <w> <h>` first if the size matters (mobile checks, responsive layouts).
2. `agent-browser open <url>`
3. Look at the page the cheapest way that answers the question:
   - Data: `agent-browser eval "<js>"` returning just the values needed, as JSON. Best for scraping and reading state.
   - Elements to act on: `agent-browser snapshot -i -c` lists interactive elements with refs like `@e12`.
   - Appearance: `agent-browser screenshot [--full] <path>.png`, then Read the file to see it.
4. Act: `click @e12`, `fill @e7 "text"`, `press Enter`. CSS selectors work in place of refs.
5. Verify the result with `eval`, a fresh `snapshot -i -c`, or a screenshot. Refs can change after navigation, so snapshot again before reusing them.
6. `agent-browser close` when done.

Chain steps in one Bash call with `&&` when the next step does not depend on reading the previous output.

## Commands

| Need | Command |
|---|---|
| Navigate | `open <url>`, `back`, `reload`, `wait <selector\|ms>` |
| Act | `click`, `fill <sel> <text>`, `type`, `press <key>`, `select <sel> <value>`, `check`, `hover`, `scroll down 500` |
| Read | `eval "<js>"`, `eval --stdin` with a heredoc for multi-line JS, `get text <sel>`, `get url`, `get title` |
| Elements | `snapshot -i -c`, `snapshot -s <css>` to scope, `find role button click --name "Save"` |
| Screenshot | `screenshot <path>`, `--full` for the whole page, `screenshot <sel> <path>` for one element |
| Emulate | `set viewport <w> <h>`, `set device "iPhone 15"`, `set media dark` |
| Visual diff | `diff screenshot --baseline <png> -o <diff.png>` reports the changed pixel ratio |
| Debug | `console`, `errors`, `network requests --filter <pattern>` |
| Tabs | `tab new <url>`, `tab list`, `tab <n>` |

## Sessions and logins

- One default browser is shared by every call. Add `--session <name>` to every command only when several agents use the browser at once.
- To stay signed in across runs, pass `--profile ~/.agent-browser/profiles/<name>` on `open`; sign in once in that profile.
