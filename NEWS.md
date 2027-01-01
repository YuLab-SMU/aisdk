# aisdk (development version)

* `delivery_review(checkpoint_calls = ...)` protects both writing and
  verification attempts from artifact work and reviewer retries. Pending
  tool turns see their current allowance. A correction can retain verified
  spans and must pass the full review again. Task details record when
  drafting and model verification first started.
* `delivery_review()` lets an isolated worker fix artifacts before closing
  its tools and revising a report. Independent requests share the existing
  deadline, model limit and usage ledger. `verify_prose()` requires a verdict
  for every span and a separate coverage assessment.
* Compact reports no longer reuse positional tool observations after
  replacing the conversation. These could overwrite evidence or stop a run.
* HTTP retries, backoff and failover routes share the total timeout. API
  replies are parsed as JSON text without interpreting paths or URLs.
* Valid tool JSON now preserves quoted code, including R row subscripts.
  Isolated agents can reserve their final turn for an answer and block
  empty post-tool responses.
* `assess_agent_run()` and `eval_task()` support named artifact checks and
  required successful tools. Evaluation reports separate runtime status,
  tool attempts and check failures. Incomplete or malformed model verdicts
  fail assessment even at permissive thresholds.
* `Agent$run_isolated()` runs a bounded task with fresh session state. It
  requires both a host allowlist and tool opt-in before any tools are usable.
* Agent registry delegation rejects incomplete responses. Project model
  settings now win when the global config uses a different spelling.

# aisdk 1.5.0

* Added companion-provider discovery and setup documentation for
  TrustedRouter through `aisdk.providers`.

* New `use_codex_subscription()` and `use_claude_subscription()` connect aisdk
  to a locally running Codex/Claude OAuth proxy (e.g. `openai-oauth` or
  `claude-auth-proxy`) so requests can bill against your existing subscription
  instead of API credits. aisdk never reads or stores subscription tokens — it
  only talks to the compatible endpoint you run yourself, for personal use.
  `subscription_proxy_status()` and `detect_subscription_proxies()` help verify
  and discover a running proxy. See the README for the terms-of-service caveats
  (notably Anthropic's Feb 2026 restriction on Claude OAuth tokens).

* The interactive model setup flow is much simpler and mostly automatic.
  The guided setup now only asks for the base URL (Enter keeps the
  default), the API key, the model, and where to save. For custom
  endpoints, the wire format (Chat Completions / Responses / Anthropic
  Messages), native tool-calling support, and `stream_options` support are
  detected automatically with tiny probe requests instead of being asked
  as questions (safe defaults apply when the endpoint is unreachable); the
  Responses state mode defaults to the self-healing `"auto"`. The save
  step shrank to global / project / session-only, with the storage format
  chosen automatically (named providers persist to `.Renviron`, custom
  endpoints to `aisdk.yaml` with the key in `.Renviron`), and custom
  setups get a name suggested from the endpoint host. Front ends can
  override detection via the new `detect_endpoint` hook in
  `default_console_prompt_hooks()`.

* The interactive terminal console moved to the new companion package
  `aisdk.console` (following the same extraction pattern as
  aisdk.providers/aisdk.shiny/aisdk.orchestration). `console_chat()`,
  `create_console_agent()`, and `create_console_tools()` are now exported
  from `aisdk.console`; core keeps everything the console shares with other
  front ends:
  - the model setup flow (`resolve_console_startup_model()`, the newly
    exported `prompt_console_provider_profile()` chooser and
    `default_console_prompt_hooks()`) and the prompt primitives
    `console_menu()`, `console_input()`, `console_confirm()` (relocated to
    `R/utils_prompts.R`, unchanged API);
  - the session event store and branching helpers, renamed from internal
    `console_*` to an exported `session_*` API (`session_append_event()`,
    `session_read_events()`, `session_event_visible_messages()`,
    `session_branch_tree()`, `session_fork_branch()`,
    `session_checkout_branch()`, `session_set_branch_summary()`,
    `session_store_id()`, `session_event_path()`); session metadata keys
    keep their historical `console_*` names so saved sessions restore
    cleanly.
* `ask_ai()` now opens the console through the companion seam: when
  `aisdk.console` is missing it offers to install it in interactive
  sessions and fails with a clear hint otherwise
  (`ask_ai(show_context = TRUE)` continues to work without the console).
* Generalized the missing-companion install prompt into an exported
  `ensure_companion_package(suffix, reason)` (the provider-specific
  `ensure_companion_provider()` now delegates to it), and exported the
  companion helpers `companion_pkg_name()`, `companion_pkg_available()`,
  `companion_pkg_get()`, `companion_install_hint()` so companion packages
  can reach optional siblings without `:::`.
* Extended the package-author extension API (exported, documented with
  `\keyword{internal}`): `compact_text_preview()`,
  `compact_tool_start_label()`, `compact_tool_result_label()`,
  `tool_result_failed()`, `create_markdown_stream_renderer()`,
  `new_tool_protocol_markup_filter()`, `new_run_state()`,
  `normalize_continue_action()`, `merge_call_options()`,
  `context_message_content_text()`, `get_console_context_metrics()`,
  `format_console_token_compact()`, `capability_model_label()`,
  `normalize_capability_model_routes()`,
  `model_capability_explicitly_unavailable()`,
  `model_ref_capability_explicitly_unavailable()`,
  `coerce_skill_registry()`, and `agent_runtime_text()`.
* Core tool logging no longer references console internals: it dispatches
  through optional `record_tool_start`/`record_tool_result` handlers on the
  environment published via the `aisdk.console_app_state` option, so any
  front end can subscribe to tool events.

# aisdk 1.4.13

* Fixed an "implicit statefulness" defect in the OpenAI Responses adapter
  (`responses_model()` / `OpenAIResponsesLanguageModel`). It previously
  resent the full conversation history every turn *and* injected
  `previous_response_id`, which double-billed tokens against first-party
  OpenAI and hard-failed (HTTP 400) from the second turn onward against
  HTTP-stateless "Responses-compatible" proxies, with no way to recover
  within a session. Server-side state is now an explicit, gated policy:
  - New `responses_state_mode` argument on `create_openai()` and
    `create_custom_provider()` (and a `responses_state_mode` /
    `responses_stateful` key in `aisdk.yaml` provider configs). Values:
    `"stateless"` (resend full history, never send `previous_response_id`),
    `"server"`/`"auto"` (chain turns via `previous_response_id`, sending
    only the new turn). First-party `create_openai()` defaults to `"auto"`;
    custom/proxy providers default to `"stateless"` so they work out of the
    box.
  - When an endpoint rejects `previous_response_id`, the model now
    auto-degrades to stateless (drops the id, resends full history, and
    stays stateless for the rest of the session) instead of getting stuck.
  - The same gating is applied to multi-turn image editing on
    `OpenAIImageModel`.
  - Replayed **assistant** turns are now serialized as `output_text`
    content (the Responses API rejects assistant `input_text`, which
    HTTP-stateless proxies surface as a 5xx upstream error from the second
    turn on). User turns continue to use `input_text`.
  - The Custom API setup flow now asks for the Responses state policy and
    persists it to `.Renviron` (`AISDK_CUSTOM_RESPONSES_STATE_MODE`) or
    `aisdk.yaml` (`responses_state_mode`).
* `console_chat()` gained a `/reset` command (and
  `ChatSession$reset_model_state()`) that clears a model's server-side
  response-id state without discarding the conversation history.
* Exported a small, stable "extension API" so that companion provider
  packages (such as `aisdk.providers`) can build on the core HTTP and
  image-handling machinery without reaching into the `aisdk` namespace:
  `api_endpoint_urls()`, `post_to_api()`, `post_multipart_to_api()`,
  `finalize_image_artifacts()`, `materialize_image_upload()`,
  `normalize_image_input_for_json()` and
  `normalize_image_input_to_url_like()`. These are documented with
  `\keyword{internal}` (kept out of the main help index) and are intended
  for package authors rather than end users; their behaviour is unchanged.
* When a model ID names a provider that lives in a companion package
  (e.g. `deepseek:...`, `kimi:...`) but that package is not installed, the
  provider registry now offers to install it in interactive sessions and,
  in non-interactive sessions, fails with a clear hint naming the package
  to install. Resolution of already-available providers is unchanged.

# aisdk 1.4.11

* Removed wall-clock elapsed-time assertions from two `r_eval`
  rejection/abort tests in `tests/testthat/test-r-introspect-tools.R`.
  The tests now rely solely on the structured output (the `REJECTED`
  status and the subprocess refusal marker), which already distinguishes
  an immediate rejection from a timeout wait. The previous
  `expect_lt(elapsed, ...)` thresholds were unreliable on loaded CRAN
  build machines (a `library(aisdk)` subprocess start alone exceeded the
  5s bound on the Fedora check farm) and are exactly the kind of timing
  test that "Writing R Extensions" advises against.
* Removed stray `Rplots*.pdf` plot artifacts that had been committed
  under `tests/testthat/`.

# aisdk 1.4.10

* Skip `r_eval` process-tree-reaping test on CRAN (it polls `pgrep`
  for `sh` + `sleep` grandchildren that the Linux kernel may reparent
  to PID 1 before `processx::kill_tree()` can finish; the TIMEOUT
  user-visible behaviour is exercised by a separate test).

# aisdk 1.4.9 (not released on CRAN)
* Layered architecture (Specification, Utilities, Providers, Core)
  with R6 classes for `Agent`, `Tool`, `Skill`, `Computer`, and
  `Telemetry`.
* Unified interface to multiple AI model providers (e.g. 'OpenAI',
  'Anthropic'), with request interception, robust error handling,
  and exponential retry delays.
* Local small language model inference, distributed 'MCP' ecosystem,
  multi-agent orchestration, progressive knowledge loading through
  skills, and a global skill store for sharing AI capabilities.
* Optional companion packages (aisdk.channels for Feishu/messaging
  integration, aisdk.skills for skill-forge tooling) are detected at
  runtime and degrade gracefully when not installed.
