# Slots

English | [中文](slots.zh.md)

Where an interface is extended, and what a contribution is. A surface is composed of named
places; a feature fills one without importing another feature's code.

## Scope

This document fixes the slot contract: a slot's name, its cardinality, its scope, the shape of
the data a contribution receives, and what a contribution is. It does not describe how a
surface is implemented, and it does not fix a widget vocabulary — a button, a field and a
panel are the renderer's concerns, not the contract's. It does not cover the protocol a
surface speaks, which is the protocol repository's, nor the server that pushes state to it,
which is `ui-server`.

## A slot has a name, a cardinality and a scope

**A slot is a named place in a surface.** Its name is a path: `<domain>.<entry>.<hole>` —
`conversation.input`, `tool.call.toolview`, `sidebar.panellist`.

| Field | Values | Meaning |
|:--|:--|:--|
| `name` | a dotted path | The place, unique in the surface |
| `cardinality` | `single`, `keyed`, `list`, `chain` | How many contributions fit and how they combine |
| `scope` | `root`, `session`, `session-maybe` | What a contribution is bound to |
| `kind` | `page`, `view`, `form`, `action` | What sort of thing a contribution is — a hint for the renderer, not a widget |

### Cardinality

| Cardinality | A contribution occupies | Combining |
|:--|:--|:--|
| `single` | the one place | one contribution; a second replaces or is refused |
| `keyed` | a key in the place | many, one per key; each key is its own entry |
| `list` | a row | many, in registration order |
| `chain` | a wrapper around the one that follows | each may render, replace or decline the next |

### Scope

| Scope | Bound to | What the contribution receives |
|:--|:--|:--|
| `root` | the surface | the surface's own context |
| `session` | one session | that session's data: history, the stream, the input |
| `session-maybe` | a session, or none | the same, possibly absent |

### Kind

**`kind` says what a contribution is for, never what widget draws it.**

| Kind | A contribution is |
|:--|:--|
| `page` | a whole central view — a workbench, a dashboard |
| `view` | a piece of display inside a page or a node |
| `form` | a set of fields over a value (settings, a model choice) |
| `action` | a control that does something when chosen |

A renderer turns a `kind` into whatever it has — a button, a menu row, a toolbar item. The
contract names no widget: a native surface and a web surface honour the same slots with
different controls.

## A contribution fills one slot

```scheme
(contribution
  (slot "main") (key "workbench-monitor")
  (kind 'page) (title "Team Monitor")
  (module "./workbench.mjs"))
```

**A contribution is data plus, where behaviour is needed, a module.** Everything a contribution
declares is plain data — the slot, its key, its kind, its title. A contribution that draws
something and handles events names an ES module; the surface loads it and hands it the slot's
data. A contribution that only supplies a label or a field names no module.

**A contribution never imports another feature's component.** It names a slot and registers
into it. Two features that both want the same place find it through the slot, not through each
other.

**A contribution carries its own disposal.** Unregistering removes it and everything it
declared beneath it; a surface that unmounts a slot removes its contributions.

## What a contribution receives

**A contribution receives the slot's data and nothing else.** The data's shape belongs to the
slot, and it is the protocol's own values — never the harness's internal state:

| Slot | Data |
|:--|:--|
| `conversation.message` | `(seq role text messageId delta)` — one message update |
| `conversation.toolcall` | `(id name arguments)` |
| `tool.call.toolview` | `(id name arguments result)` — one tool call with its result |
| `conversation.request` | `(id kind payload)` — an approval or a question, with its options |
| `conversation.input` | `(mode draft)` — the draft and its input mode |
| `conversation.input.activity` | the session's context |
| `sidebar.session` | one session summary: `(id state lastActivity title)` |
| `sidebar.panellist` | the surface's context |
| `models.selector` | the model list: `(id provider window label …)` |
| `settings.section` | the settings context |
| `main` | the surface's context — a `root`-scoped page |

**A slot that has never been declared is not a place.** Registering into a slot nobody declared
fails: the place is declared by the component that renders it, so an undeclared name has no
renderer and no lifetime.

## A page is a keyed entry of `main`

**`main` is a keyed, root-scoped slot: a key is a whole central view.** The conversation is the
key `conversation`; another key is another page — a workbench over several repositories, a
monitor for a team of agents, a settings screen.

**A page that wants its own extension points declares them.** A slot is declared by the
component that renders it, so a page may declare child slots under its own key, and other
features contribute to those. Depth is a page's own decision.

**A page names its entry where the surface lists views.** `sidebar.panellist` is the list a
sidebar draws; a `main` key has a row there, and choosing the row selects the page.

## The window around the conversation

**The window is a frame with a top bar, a left rail, a centre and an optional right rail.** Each
edge is a slot, so a feature contributes to the frame rather than being hard-coded into it.

| Slot | Cardinality | Scope | Kind | Data |
|:--|:--|:--|:--|:--|
| `topbar.aux` | `list` | `root` | `action` | the surface's context |
| `sidebar.rail.top` | `list` | `root` | `action` | the surface's context — the management entries |
| `sidebar.rail.bottom` | `list` | `root` | `action` | the surface's context — settings and the connection facts |
| `sidebar.right.tab` | `keyed` | `session-maybe` | `view` | the session's context — a panel on the right rail |
| `conversation.view` | `list` | `session` | `view` | the session's context — a view of the session |

**`conversation.view` is the session's view ring.** A view is a contribution: the conversation is
one, a trajectory ledger and an audit view are others. The view tab bar is drawn only while two
or more views are available; a session remembers the view it was left on.

**Around the composer are two more slot lists.** Above it, the dock the reader sees the session's
active work in; below it, the status bar:

| Slot | Cardinality | Scope | Kind | Data |
|:--|:--|:--|:--|:--|
| `conversation.dock` | `list` | `session` | `view` | the session's context — queued work, jobs, subagents, todo, goal |
| `conversation.status` | `list` | `session` | `view` | the session's context — the pressure reading it was given, and no figure it was not |

**An empty slot draws nothing.** A contribution that has nothing to say for the current state
renders nothing and occupies no space; a dock or a status bar with no contributions is not drawn
at all.

**Every slot's data is the protocol's or the interface's own.** A contribution that would need
something else is asking for a protocol change, not for a second data path.

## Settings are sections of one list

**`settings.section` is a list, root-scoped.** Each section is a `form`-kind contribution over one
namespace of configuration: a general section, a models section, a section per plugin that
owns settings.

**A section's deployment fields read and write through the configuration contract.**
`config/describe` and `config/set`, defined in the core repository's Configuration
document, are the one place the deployment's own document is read or changed; the section
asks the interface server's proxy of those methods and invents no second store for them.
Interface settings — theme, view state, renderer preference — are the interface server's
own, and are not deployment configuration.

## What this contract does not do

| It is not | Whose |
|:--|:--|
| A widget library — buttons, fields, dialogs | The renderer's |
| A styling system | The renderer's |
| The data that fills a slot | The slot's own declaration, from the protocol |
| A capability: a contribution may do what the surface lets it | The surface's access rule |

**No slot is a back door.** A contribution that needs something the protocol does not carry asks
for the protocol to carry it; it does not read the harness's state. A slot's data is protocol
values or the interface's own state, never the harness's internals.
