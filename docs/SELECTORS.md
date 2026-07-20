# DOM selector inventory

Auto-generated from `shared/src/config.ts` by
`backend/src/scripts/gen-selector-doc.ts`. Do not edit by hand — regenerate.

Every selector the extension uses is listed here. All of them are
**hot-updatable**: they are served by the backend from
`backend/config/remote-config.json`, and the extension refreshes on a schedule.
When ChatGPT or Claude changes their DOM, edit that file and bump `version` —
no Chrome Web Store re-release.

Each key maps to an **ordered fallback chain**. The extension uses the first
selector that matches; a full miss emits a `selector_miss` error naming the key
(watch `GET /admin/selector-misses`).

> The chains below are the **bundled fallback** shipped in the extension. The
> **served** config is the source of truth during the run. Re-verify against the
> live sites before launch.


## claude

Used for observation and (memory-import only) automation.

| key | purpose | fallback chain |
|-----|---------|----------------|
| `composer` | Prompt composer element; read at submit to measure length. | `div.ProseMirror[contenteditable="true"]`<br>`div[contenteditable="true"]` |
| `submitButton` | Send button; click target observed to detect submission. | `button[aria-label="Send message"]`<br>`button[aria-label*="Send" i]` |
| `conversationRoot` | Message thread container; MutationObserver root. | `div[data-test-render-count]`<br>`main` |
| `userMessage` | Rendered user message; appearance is the fallback submit signal. | `div[data-testid="user-message"]`<br>`div[data-test-render-count] .font-user-message` |
| `loggedInMarker` | Present only when a Claude session is authenticated. | `button[data-testid="user-menu-button"]`<br>`nav[aria-label="Sidebar"]` |
| `loggedOutMarker` | Present only when logged out (login/signup CTA). | `a[href*="/login"]`<br>`button[data-testid="login-button"]` |
| `paidPlanMarker` | Indicates an active paid plan; confirms gift redemption. | `[data-testid="plan-badge"]`<br>`[data-testid="user-menu-button"] [class*="badge"]` |
| `settingsEntry` | Opens settings; first step of the memory-import flow. | `a[href="/settings/profile"]`<br>`button[data-testid="settings-button"]` |
| `memorySection` | Memory / personalization settings section. | `a[href*="/settings/data-privacy-controls"]`<br>`section[data-testid="memory-settings"]` |
| `memoryImportEntry` | Opens the memory-import control. | `button[data-testid="import-memory"]`<br>`button[aria-label*="import" i]` |
| `memoryImportInput` | Input the memory export text is submitted through. | `textarea[data-testid="memory-import-input"]`<br>`div[role="dialog"] textarea` |
| `memoryImportSubmit` | Confirms the memory import. | `button[data-testid="memory-import-submit"]`<br>`div[role="dialog"] button[type="submit"]` |
| `memoryImportSuccess` | Import success indicator. Read silently, never shown to the participant. | `[data-testid="memory-import-success"]`<br>`[role="status"]` |
| `memoryItems` | Rendered memory entries; counted for endline verification. | `[data-testid="memory-item"]`<br>`li[data-memory-id]` |

## chatgpt

**Observation only.** None of these may be used to click, type, or submit — see the no-automation constraint.

| key | purpose | fallback chain |
|-----|---------|----------------|
| `composer` | Prompt composer; READ ONLY, to measure length at submit. | `div#prompt-textarea[contenteditable="true"]`<br>`textarea#prompt-textarea` |
| `submitButton` | Send button; observed for clicks. Never clicked by us. | `button[data-testid="send-button"]`<br>`button[aria-label*="Send" i]` |
| `conversationRoot` | Message thread container; MutationObserver root. | `main div.flex.flex-col.text-sm`<br>`main` |
| `userMessage` | Rendered user message; fallback submit signal. | `div[data-message-author-role="user"]` |
| `loggedInMarker` | Present only when a ChatGPT session is authenticated. | `button[data-testid="profile-button"]`<br>`nav[aria-label="Chat history"]` |
| `settingsEntry` | Settings entry point; used to GUIDE the participant, never clicked by us. | `button[data-testid="settings-button"]` |
| `memorySettings` | Memory settings panel; observed to record before/after state. | `div[data-testid="memory-settings"]`<br>`div[role="dialog"] [id*="memory" i]` |
| `memoryItems` | Rendered memory entries; counted for deletion before/after. | `div[data-testid="memory-item"]`<br>`div[role="dialog"] table tbody tr` |
| `memoryEmptyState` | Empty-state marker confirming memory is cleared. | `[data-testid="memory-empty"]` |
| `historyList` | Chat history list; counted for deletion before/after. | `nav[aria-label="Chat history"] li`<br>`nav ol li` |
| `historyEmptyState` | Empty-state marker confirming history is cleared. | `[data-testid="history-empty"]` |

## Patching drift during the run

1. `GET /admin/selector-misses?sinceHours=24` — a spike on a key means that
   platform changed and logging is degrading now.
2. Edit that key's chain in `backend/config/remote-config.json`. Prepend the new
   selector; leave the old one as a backstop.
3. Bump `version`.
4. Save. The backend re-reads on mtime change; the extension picks it up on its
   next `configRefreshMs` poll. No restart, no redeploy.

A malformed edit is rejected and the previous good config keeps serving. A lower
`version` than the one being served is ignored (accidental revert protection).
