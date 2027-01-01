# Server-side rendering plus a real-time channel

The browser client for Eutopia. The interface server turns protocol messages into
interface state, holds one or more sessions with the harness, and pushes streaming updates
to the browser.

An interface is a client, not part of the harness process. It connects through the
protocol on equal footing with a command-line client, and it cannot bypass it.

`eutopia-ui-server` is the component this repository ships.

## Scope

This document covers what the interface server is, what it may and may not do, and where
its boundary lies. It does not describe how an interface is implemented, and it does not
cover visual design — the choice of framework, of rendering strategy and of styling is an
implementation decision, not a contract. It does not cover the protocol it speaks, which
belongs to the protocol repository, nor the desktop shell that carries this code, which is
`eutopia-desktop`.

## The server is a separate process

It does not sit inside the harness. It reaches the harness through the protocol, the same
way a command-line client does.

| Does | Does not |
|:--|:--|
| Turns protocol messages into interface state | Read the harness's internal state |
| Holds one or more sessions with the harness | Decide anything on the harness's behalf |
| Pushes streaming updates to the browser | Cache data — it becomes a second source of truth |

**The server decides nothing for the user.** An approval, a cancellation, a session switch
— each originates from the user, passes through the server, and reaches the harness.

**A cache is a second source of truth.** Two sources of truth disagree, and the one the
user is looking at is not necessarily the one the harness holds.

**The process speaks UTF-8 whatever the environment says.** A port's encoding is fixed when
it is opened, and Guile takes it from the locale the process started with; a service manager
that passes no `LANG` leaves the process on `ANSI_X3.4-1968`, and every character above
U+007F becomes `?` before anything reads it back. The adapter sets a UTF-8 locale itself at
start-up rather than trusting whoever started it.

## The interface infers no state beyond the stream

It displays what the harness pushes. A "thinking" indicator the interface invents is not
part of the protocol, and neither is any other state the harness did not send.

**An interface that guesses is an interface that lies.** A state shown without the harness
having said it is a claim about the harness that nobody made.

**What the server derives from the stream is a projection, not an invention.** A status dot —
working, needs-input, unread — is computed from what arrived; a state nothing said is a guess.

## It speaks the protocol's own wire

**The harness connection is one XML document per message.** The method's name is the element,
`id` the only attribute, every parameter and result field a child element — the transport
[Protocol](https://github.com/Astra-Lab-Group/eutopia/blob/master/docs/reference/protocol.md)
fixes. The server writes a request document and answers the reply carrying the same `id`;
the browser's routes speak JSON to the browser and XML to the harness, never the reverse.

**A connection starts with `hello`.** The first call on the connection sends it — the wire's
version, the kind `ui-server`, the capability set — and the server's own `hello` is what makes
the connection usable: a method sent before it is refused as a protocol error.

**A notification names the session it is about.** A `session-update` is handed to the
subscribers of the session its `session` child names; where it names none, to all of them. A
`session-request` is the same shape and reaches the same subscribers.

## It serves the interface's own files

**The server hands the browser the interface's built files: the page, its script and its
stylesheet.** A directory is named at start; `GET /` answers its `index.html`, and every
other `GET` for a file under it answers that file with a media type from its extension. A
path is resolved inside the root and never outside it — a request for `../` is refused, not
followed.

**The interface's files and the protocol's routes are one origin.** The page is served at
`/` and the routes at `/api/...` and `/events`, so a browser calls its own origin and names
no harness address (webui.md §The interface talks to the interface server only).

**A file that is not there answers 404, not the page.** A missing script is a 404; the page
itself is only answered for the paths that mean "the page".

## One held connection is not a stopped server

**A streaming connection must not block the others.** One tab's event stream is held open for
as long as the tab lives; every other request — another tab's stream, a route call, a page
load — is served while it is held.

**Requests are served concurrently, not one after another.** A request that reads a page or
answers a route does not wait for an unrelated stream to close.

## One tab is one connection

**Each browser tab is a connection of its own to the harness.** A second tab on the same
session is a second client, so the session's ownership rules apply between them: one holds
the turn, the other observes, and a refusal names the holder.

**The server keeps the interface's own state** — the tab table, where the user last read, an
unread count. That is the user's view, not the harness's state, and it is the one thing the
server stores.

**The handshake's answer is kept as what this connection reached.** A connection's `hello`
carries the harness's own statement about itself — its program version and the commit behind
it (protocol.md §Handshake) — and the server keeps that answer and serves it at
`GET /api/peer`. It is the peer's statement, not a value the server supplies: a field the
harness did not state is absent, so the surface shows it did not say rather than a version
nobody claimed.

**The same answer carries what this build states about itself, under `server`.** A surface
shows four versions — the harness's, the interface server's, the shell's, and the WebUI
build's (webui.md §Version and connection facts) — and only the harness's came through the
handshake. The interface server reads its own from the environment the build put it in
(`EUTOPIA_RELEASE`, `EUTOPIA_COMMIT`), never from a value hard-coded in the source: a tree
claiming a release it is not would be a claim nobody made. A build that supplied nothing has
no `server` field at all — absent, not empty, so the surface can tell "did not say" from
"said nothing".

## A missing capability is a protocol gap

An interface that needs something the protocol does not carry has two routes:

| Route | Method |
|:--|:--|
| Correct | Add a method to the protocol |
| Forbidden | Read the harness's internal state |

**The second is forbidden outright.** A feature that can only be built through a back door
means the protocol is missing a capability. Add the protocol, not the back door.

## The desktop build shares this code

The desktop client differs from the web client only in its shell: a host that provides a
window and local file access. It is not a second interface implementation, so a change
here reaches the desktop too.

## What this component does not decide

It does not decide which instance, model or identity a session uses — those are values the
composition carries, and the server passes them on.

It does not decide what a user may do. Whether an approval is required, and of whom, is
the execution layer's question; the server presents what the harness asks and returns what
the user chose.

## Composition

`web` is named in the composition alongside the instance it talks to, so a deployment
reached only through a command line or a protocol surface carries no interface server. The
`web` profile names the interface server as the GUI's adapter — **a separate process**, not
a component loaded into the harness — and a `(serve web)` clause on the harness side: the
protocol surface the interface server connects to.

**The adapter starts one child harness.** Its standard streams coordinate start-up and
shutdown. The harness listens on a private Unix socket. Each tab opens an event stream;
the server binds it to a fresh direct connection and returns a transient routing handle.
The tab sends the handle in the `X-Eutopia-Tab` header on API calls, never in a URL.
The handle is not a harness credential or a claim. Closing the stream invalidates it and
closes the socket. Reconnection requires a fresh attachment. A `session/request-settled`
event removes only the card for that request. `port` and `assets` configure HTTP and files.

**It is the protocol-direct client, as an ACP client is protocol-acp's.** The harness holds
the protocol surfaces — protocol-acp, protocol-a2a, protocol-direct — and the caller is
outside each: an ACP client for one, another agent for the next, the interface server for
protocol-direct. The interface server turns that protocol into what a GUI can read
(HTTP + SSE). A browser tab or a native shell is a client of the interface server and
never speaks to the harness directly.

## The obligation it carries

The layer this belongs to is necessary: a complete agent can be reached from a browser.
`web` ships with the harness, and it has no "disabled" configuration — a deployment that
runs no browser client names no server, rather than switching the component off.
