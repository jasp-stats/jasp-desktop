# AiBridge design notes

Notes and diagrams for the AI chat feature: `AiBridge` (`Desktop/ai/aiBridge.{h,cpp}`), the chat
page (`Desktop/html/js/chat-bridge.js`, `Desktop/components/JASP/Widgets/ChatWindow.qml`) and the
Entra ID sign-in (`Desktop/auth/`).

## Diagrams

Each diagram has a Mermaid source (`.mmd`) and a rendered `.svg`.

- [`01_intro_flow`](01_intro_flow.mmd) ([SVG](01_intro_flow.svg)): page load and the intro (greeting) message.
- [`02_user_message_flow`](02_user_message_flow.mmd) ([SVG](02_user_message_flow.svg)): a user message from deep-chat through `startStream()` to the streamed reply.
- [`03_tool_call_loop`](03_tool_call_loop.mmd) ([SVG](03_tool_call_loop.svg)): tool-call fragments, dispatch to `JaspRpcDispatcher`, and the follow-up request.
- [`04_clear_chat_flow`](04_clear_chat_flow.mmd) ([SVG](04_clear_chat_flow.svg)): reset or config change, including the deferred clear while `AiBridge` is busy.
- [`05_buffers_delta_merge`](05_buffers_delta_merge.mmd) ([SVG](05_buffers_delta_merge.svg)): SSE line buffering and how deltas are merged.
- [`06_two_path_architecture`](06_two_path_architecture.mmd) ([SVG](06_two_path_architecture.svg)): the intro path and the normal path in `chat-bridge.js`, switched on `currentSignals`.
- [`07_overview`](07_overview.mmd) ([SVG](07_overview.svg)): overview of the QML, HTML, JS and C++ parts.

`01_intro_flow.svg` predates the last change to `01_intro_flow.mmd` (config signals now go
through `onEffectiveConfigMaybeChanged`). Re-render it.

[`render_mermaid.py`](render_mermaid.py) renders every `.mmd` to `.svg`. It needs the Python
`playwright` package with its Chromium browser, and network access, because the page loads
Mermaid 10 from a CDN.

## Entra ID sign-in

- [`08_entra_auth_plan.md`](08_entra_auth_plan.md): implementation plan and status of the Entra ID
  (OIDC) sign-in, the Azure setup, gateway (APIM / LiteLLM) notes, and research records.
- [`10_apim_test_checklist.md`](10_apim_test_checklist.md): the Azure API Management gateway
  configuration that was verified end-to-end, with diagnostics.

There is no `09`: the agent brief was deleted on purpose (commit 9f2f7bf35), because
`08_entra_auth_plan.md` is the single source for status and next steps.
