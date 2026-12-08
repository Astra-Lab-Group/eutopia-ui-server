# Eutopia web

Server-side rendering plus a real-time channel — the browser client for Eutopia.

| Component | Responsibility |
|:--|:--|
| [`eutopia-ui-server`](reference/ui-server.md) | Server-side rendering plus a real-time channel |

An interface is a client, not part of the harness process. It connects through the
protocol, on equal footing with a command-line client, and it cannot bypass it. The server
decides nothing for the user, caches nothing, and infers no state beyond the stream.

The choice of framework, of rendering strategy and of styling is an implementation
decision, not a contract.
