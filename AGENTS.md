# Working agreement

Read this before changing anything in this repository. It states what must stay true, not how to
do a task.

## What this repository is

`eutopia-ui-server` — server-side rendering plus a real-time channel. The browser client for
Eutopia, and the interface code the desktop build reuses.

The design this implements is [Eutopia's architecture](https://github.com/Astra-Lab-Group/eutopia).

## Hard rules

1. **The interface is a client, not part of the harness.** It connects through the
   protocol, on equal footing with a command-line client, and it cannot bypass it. A
   feature that needs the harness's internal state means the protocol is missing a
   capability — add the capability to the protocol rather than reaching past it.
2. **The server decides nothing for the user.** An approval, a cancellation, a session
   switch — each originates from the user, passes through the server, and reaches the
   harness.
3. **The server does not cache.** A cached value becomes a second source of truth, and
   two sources of truth disagree.
4. **The interface infers no state beyond the stream.** It displays what the harness
   pushes. A "thinking" indicator the interface invents is not part of the protocol.
5. **No back door.** A feature that can only be built by reading the harness's internal
   state is a protocol gap. Add the protocol method, not the back door.
6. **The desktop build shares this code.** It differs only in its shell, so a change here
   reaches the desktop too.
7. **`master` receives nothing but merges.** Work on `feature/<topic>`, merge into
   `development`, reach `master` through a pull request.
8. **No private topology in committed content.**

## Document rules

- Type first: reference states *what*, explanation states *why*, how-to states *steps*.
- Each document has a scope section stating what it fixes and at what granularity.
- Links, never copies. Mermaid for diagrams.

## Commits

- Signed; the identity is in `AGENTS.local.md`.
