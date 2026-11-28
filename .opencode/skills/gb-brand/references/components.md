# Component contracts · web first

These are reusable elements, not a dashboard specification. The plain HTML/CSS
implementation is in `../assets/web.css`; examples live in the repository showcase.
Use existing project primitives when they can satisfy these contracts.

## Surfaces and cards

Default / interactive / selected / attention variants share one radius and spacing.
An ordinary card is an `article` or `section`, not a clickable `div`. Give navigation
a real link and an action a button. Avoid nested interactive elements inside a
whole-card button/link. Selected state needs a label or `aria-pressed`/`aria-current`
appropriate to the actual control, not just a green border. Selection is not a
positive outcome; use accent styling rather than a success badge.

Provide a clear heading, primary content, optional metadata and explicit action.
Do not hide vital errors behind hover. A card should remain readable with long
names and missing values; allow wrapping and use “Not available,” not zero.

## Status badges

Badges are noninteractive labels. A decorative dot is `aria-hidden`.

| Domain | States | Treatment |
| --- | --- | --- |
| Machine health | Healthy, degraded, failed, unknown | Green, amber, readable terracotta, muted |
| Reachability | Reachable, unreachable, unknown | Explicit label; no inference about cause |
| Task lifecycle | Queued, running, needs input, succeeded, failed, canceled | Info, info, amber, green, readable terracotta, muted |
| Freshness | Current, stale, never reported | Text timestamp; stale warning or unknown treatment |

A running task is not yet successful. A completed task can have a failed outcome.
A fresh connection is not proof of machine health. Keep these dimensions distinct
in the consuming application's data model; the design system only defines display.

## Metrics and metadata

Name + value + unit + observation time. Use `dl`, `dt`, `dd` for labeled values.
Use tabular numerals, avoid false precision, and do not communicate trends without
a period and comparison baseline. Missing metrics show a textual explanation.
Charts require labels, units, a non-color distinction, and a text/table alternative;
this release does not supply a complete chart library or categorical palette.

## Progress and task rows

- Known total: labeled native `progress` with `value`/`max`, visible value, units.
- Unknown total: native `progress` without `value`; say “Total not reported.”
- Stage-only work: show stage and elapsed duration without a percentage.
- Pending/stalled/failed: visible text, not an eternally advancing animation.
- Success/failure/cancelation: explicit terminal label, not just a full progress bar.

Programmatic progress names describe the work, not just “Progress.” Never use a
timer to fabricate completion. Announce meaningful changes, not each tick.
Rows need title, state, optional stage, elapsed time, and freshness when relevant.

## Buttons and links

Primary green-filled / secondary bordered / quiet text / danger variants.
Use the dedicated amber-orange `accent-highlight` for primary hover, not success
green or vivid signature orange. Hover emphasis does not imply a warning; retain
explicit labels for attention states.
Danger text/borders use readable `error`, not original dark `error-base`.
One dominant primary action per local group. Use a link for navigation, button for
actions. Minimum web control height 44px by default. Visible labels are preferred;
icon-only controls require an accessible name and equivalent discoverability.
For busy controls preserve the label/context, prevent duplicate submission, and
expose busy state. Explain why an important action is unavailable; disabled controls
alone are not a discoverable explanation.

## Form fields and filters

Visible label, optional hint, validation message linked with `aria-describedby`.
Invalid fields use `aria-invalid="true"` plus explanatory text, not only a red border.
Search filters need a label even if the placeholder is descriptive.
Use native checkboxes/selects until a genuine need justifies custom behavior.
Don't build fake interactive controls in a static design specimen.

## Tables and activity

Use native tables with captions and scoped header cells. Keep a readable minimum
width inside a labeled, keyboard-scrollable region on narrow displays. Tables are
not ARIA grids unless they truly implement spreadsheet-style keyboard interaction.
Do not reorder rows during refresh while someone is reading/interacting.
Activity is a semantic list with event text and labeled time; no endless live-region
announcements. Exact time can supplement relative time.

## Detail panels and disclosure

Use native `details`/`summary` for inline disclosure. For modal detail use native
`dialog.showModal()`, an accessible title, visible close button, Escape support,
contained focus, and return focus to the opener. Nonmodal side panels are regions,
not dialogs; don't trap focus in them. Do not require a mouse hover to open details.

## Feedback states

- Empty: explain scope and absence; offer an action only when one exists.
- Loading: readable loading text, `aria-busy` on the affected region, optional
  decorative static skeleton. Retain previous data during background refresh.
- Stale: retain data, label its age and the failed/late observation separately.
- Error: describe what failed and recovery when known; reserve `role="alert"` for
  newly occurring urgent messages, not every persistent example or list row.
- Notice/toast: `role="status"` for nonurgent outcomes, persistent alternative
  for important information. No forced short timeout.

## Navigation

Use a labeled `nav` and real links with `aria-current="page"` when appropriate.
Anchor navigation works for a small reference page. A segmented filter is a group
of buttons or form controls, not automatically a tablist; real tabs require the
full keyboard/selection/panel behavior.
