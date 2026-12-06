# OChat Desktop initial-release design

Implement the macOS Apple Silicon workbench against the interactive design, visual tour, and component specifications. The approved dark interface uses a native reading face, colored identities for different objects, and one clear primary action within a decision. Opening a conversation, editing a working copy and operating a runtime are separate activities.

| Build or review | Read | Exercise in the reference |
| --- | --- | --- |
| Shared style, tokens, native drawing and accessibility | [Foundation](foundation.md) | Compare type, color, paint order, state, focus and materials. Apply the secondary-sheet rule below. |
| Window, navigation, workspace, palette, status, session creation and lifetime | [Shell](shell.md) | First launch → New session. Search a conversation hit. Switch back and forward. Try the window behavior study. |
| Session and collection library, search, metadata and organization | [Library](library.md) | Sessions → Editor work → Manage collection. Inspect a session row, change scope, or try a read-only host. |
| Runtime host and provider settings | [Hosts](hosts.md) | Runtime hosts → Build host. Compare pairing, sign-in, expired event cursor and a changed identity. |
| Conversation, inspector and agent capabilities | [Conversation](conversation.md) | Review the editor recovery flow → Session inspector. Try Details, Runs, Goals, Schedules, Skills and Recovery. |
| Authoring, editor, language services and consoles | [Studio](studio.md) | Open Agent Studio from that conversation. Compare draft, saved and published revisions. Run a fixture and move the same REPL between dock, tab and expanded view. |

## Open the kit

Extract the desktop design reference ZIP into a private working directory. Open **beauty-review/visual-tour.html** in a browser. Its view selector changes the screenshot; clicking a screenshot opens the full-resolution capture. Choose **Open interactive mockup** or open **mockups/session-overview-preview.html** directly. Both work offline. The interactive file embeds icons, fonts, style and behavior. Use a fresh browser profile for pristine example sessions. Reopen with the same profile to exercise retained drafts and routes. Screenshots show particular fixture states. To recreate a richer console, enter `21 + 21`, then `Task.pure(8)`, then `:run 1`.

The kit has native chapters in `spec/`, the source drawing in `spec/assets/permission-gate.svg`, and readable design source under `reference-source/`. The top-level manifest identifies the exact reference files and revisions. The tour includes the Sessions overview refinement requested after the initial approval. The prior approved ten-view reference remains the visual baseline for the other surfaces.

## When two references differ

1. Use the controller and service contracts for authority, persistence, side effects, current state and failure behavior. A fixture row, spinner settling after a timer, or browser storage key is demonstration data.
2. Use the component chapters, the finalized New Session sheet, the configuration views and the visual tour for appearance. **An older-looking form inherits the finalized design.** This includes Create and Edit reached from the session inspector. Preserve the form's actual fields and order dependencies, selected values, scope, destructive consequences, validation and cancel/return flow. Apply the family’s typography, grouping, control sizes, inset, footer, colors, focus and compact layout. See [the worked example](foundation.md#secondary-create-edit-and-confirmation-sheets).
3. Use the interactive reference to inspect hover, focus, menus, navigation, anchor placement and occupied/empty/error states. A deliberate variation for a native platform control must preserve the hierarchy, legibility, accessibility and outcome. Record a material difference for design review. Additional unpictured states inherit their closest existing component family.

## Implementer and reviewer handoff

Before starting a surface, open its tour image at original size and perform its walkthrough. Note the reference state, window **content** dimensions, screenshot scale, relevant chapter, and native primitives. For a new secondary sheet identify the polished parent component and the controller operation.

Before acceptance compare the native capture and reference side by side at matching content size, with the same state. Check a regular window and the narrowest materially different layout for the change. Review reading order, first action, text size and weight, line wrapping, baselines, inset and alignment, selected/disabled/hover/focus, icon/stroke and color, surfaces and gradients. Exercise keyboard and accessibility names. Test the action and cancellation path against the actual host or controlled test service. Include appearance preferences or an error state when the component changes them. Record differences and their disposition. Reuse shared fixtures and native acceptance paths; one clear comparison per distinct state is more informative than a screenshot for every button.

Every submitted change to a desktop surface needs independent design review. Supply the exact revision, reference state, matched native captures and interaction steps. The reviewer opens the reference and exercises the native interaction. If layout, controls, focus or behavior diverge from the approved design, return the change to its implementer with the expected result. Accept it after the reviewer verifies the corrected revision. For changes beneath a view, exercise the observable contract through its consumer and identify which change owns visual acceptance.

Prototype behavior can be inspected without provider credentials. Qualify runtime, file grants, accessibility roles and names, ordinary keyboard editing and focus, native marked-text handling, contrast and legibility at 2× backing scale, renderer and packaging on the target for the initial milestone. The [macOS workload and input evidence policy](../desktop-macos-qualification.md#workload-and-input-evidence) defines the retained IME checks and defers alternate-scale legibility checks and the manual Japanese candidate and spoken VoiceOver walkthroughs. Related service contracts are documented in the desktop runtime integration, session workflows and authoring integration design notes.
