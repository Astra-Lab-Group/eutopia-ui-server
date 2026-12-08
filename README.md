# Eutopia web

Server-side rendering plus a real-time channel — the browser client for Eutopia. The
interface server turns protocol messages into interface state, holds sessions with the
harness, and pushes streaming updates to the browser.

An interface is a client, not part of the harness process. It connects through the
protocol on equal footing with a command-line client, and it cannot bypass it.

| Component | Responsibility |
|:--|:--|
| `eutopia-ui-server` | Server-side rendering plus a real-time channel |

The contract for this component is in [`docs/reference/`](docs/reference/), in English and
Chinese, with a record that keeps the two sides in step.

## 中文

Eutopia 的浏览器客户端：服务端渲染加一条实时通道。界面服务器把协议消息转成界面状态、
持有与 harness 的会话、并把流式更新推给浏览器。

**界面是客户端，不是 harness 进程的一部分。** 它经由协议连接，与命令行客户端平起平坐，
**而且绕不过它**。

| 组件 | 职责 |
|:--|:--|
| `eutopia-ui-server` | 服务端渲染加一条实时通道 |

本组件的契约在 [`docs/reference/`](docs/reference/)，中英双语，并有记录文件保持两侧同步。
