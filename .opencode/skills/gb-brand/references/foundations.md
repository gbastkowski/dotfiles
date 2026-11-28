# Foundations · draft 0.2

## Origin and direction

The palette starts with Gunnar's existing Hyprland desktop: `quickshell/shell.qml`,
`.config/waybar/style.css`, `hypr/hyprland.conf`, and menu styling in dotfiles.
Boxes, typography structure, and motion originate in the local GSD presentation,
`presentation.css` and `index.html` in `chapter/gsd`, inspected in November 2026.
This is provenance, not a runtime dependency: all required values are bundled here.
The source desktop and presentation are unchanged. No organization name, third-party
presentation text, or workflow diagram is incorporated into this personal brand.

Desired character: **calm, precise, technically confident, approachable**.
The revised direction combines warm desktop-derived neutrals with a fresh green
primary accent, amber-orange interaction highlights, amber attention and an orange signature, while
retaining the presentation's boxes, transitions, and font structure. New component
behavior and semantic extensions remain reviewable proposals.

## Color

Read `../assets/tokens.json` for authoritative values and descriptions.

| Role | Value | Use |
| --- | --- | --- |
| Background | `#161411` | Warm dark canvas from desktop interaction/backdrop tones |
| Surface (harmonized) | `#2c2e2b` | Neutral charcoal with a slight green undertone |
| Active surface (derived) | `#30352e` | Subtly lighter green-tinted selected panel, with green border |
| Text | `#f3efe5` | Existing cream text |
| Muted text | `#d8d0bf` | Existing secondary labels, not disabled opacity |
| Accent (adapted) | `#60d468` | Vibrant green; primary actions and selection |
| Accent highlight (adapted) | `#f0ad5a` | Warm amber-orange for primary hover |
| Signature | `#ff3d00` | Existing Hyprland active-border orange; restricted emphasis |
| Success (harmonized) | `#62b86a` | Related, darker green for positive outcomes, not selection or running state |
| Attention | `#f0c674` | Labeled warnings, needs input, focus outline |
| Error base | `#c65d4a` | Original terracotta; decorative reference, not normal text |
| Error (adapted) | `#ed9885` | Readable lighter terracotta for failure/destructive semantics |
| Information (adapted) | `#b1c8d1` | Quiet blue-gray for informational/queued/running states |
| Decorative border (derived) | `#514b44` | Quiet warm border |
| Strong border (derived) | `#a29888` | Control boundaries |

Colors do not carry meaning alone. Green used on a heading does not imply success.
Fresh brand green is a brighter adaptation of the desktop's green family, not an exact
color copied from its config. The harmonized darker green stays in the same hue
family and remains reserved for positive
status; use explicit labels to distinguish selection from successful outcomes.
Pair state colors with a text label and, where useful, a distinct icon. Amber stays
independent of the primary accent for attention and keyboard focus. Warm amber-orange
also highlights interactions; a hovered button is not a warning. Labels establish
the difference. Running work uses informational styling, not success
green. Unknown/stale is not success and not automatically failure.
Use colors only on their documented dark surfaces, not as normal text on white.

Orange and original terracotta do not reach normal-text contrast on all surfaces.
Use orange sparingly for borders/decorative emphasis or large display punctuation;
use dark `on-signature` text if labeling an orange sample. Use the lighter `error`
token for readable failure text. Do not substitute `error-base` in danger controls.
Do not lighten the supported card backgrounds without rechecking success-green
contrast; its lowest tested text contrast is about 5.13:1 on the active surface.
Opaque surfaces establish the reference palette; transparency needs fresh checks.
Keep the elevation order canvas → default surface → active surface progressively
lighter. The harmonized surfaces replace the source desktop's blue-purple charcoal
and the earlier darker brown selection; the source desktop itself is not changed.

The quiet panel border is decorative. Input boundaries, progress tracks, and focus
indicators use stronger tokens; a decorative border is not sufficient to identify
an actionable control. Avoid opacity on readable secondary text.

## Typography

Sans stack: Arial, Helvetica, sans-serif. Monospace: system monospace fallbacks.
No font download required. Token names describe roles:

- Display: 3.5rem maximum for specimen/marketing headings, responsive on narrow screens.
- Page title: 2rem; section: 1.375rem; card title: 1.125rem.
- Body: 1rem / 1.5. Supporting text: 0.875rem.
- Eyebrow: 0.75rem, bold, uppercase, 0.14em tracking; use sparingly.
- Values: tabular numerals; monospace for durations, identifiers, timestamps, logs.

Keep body text sentence case. Tight tracking belongs on large headings, not labels
or technical values. Use a coherent hierarchy, not the source slide's absolute sizes.
Respect browser zoom and user text scaling.

## Space and shape

Use a 4px-derived scale: 4, 8, 12, 16, 24, 32, 48, 64px, expressed in rem on web.
Default card padding is 24px; reduce to 16px on narrow displays. Group related
items with 8–16px gaps and separate sections with 32–48px.

Keep corners restrained: cards 8px, nested surfaces 6px, controls and badges 4px.
Progress tracks use the control radius; status dots remain circles. The hierarchy
comes from surfaces, borders, spacing, and type rather than large curves or pills.
A border and tonal surface should do most of the work.
Reserve shadow for floating layers, not every box.

Use normal document flow and responsive grid. No fixed-width presentation canvas,
forced fullscreen, scroll interception, or arbitrary absolute positioning.

## Motion

The source uses 250ms reveals, 500ms fades, and a 950ms camera with
`cubic-bezier(.22,.75,.16,1)`. Preserve its easing character, not its camera behavior.

- Fast 150ms: small hover/control feedback.
- Standard 250ms: border, surface, modest reveal.
- Deliberate 400ms: optional view/detail entrance.
- Translate at most 8px; no bouncing or dramatic zoom.
- Do not animate every metric update or reorder focused content.
- Never delay useful content until an animation completes.
- Reduced motion disables nonessential transitions and animations.
- No perpetual shimmer or blinking health indicators.

## Content

Say what happened, what is known, and what the user can do. “No recent report;
last seen 12 minutes ago” is more honest than “Offline” when only telemetry is
missing. “Running · verifying files” is better than an invented 73%.
Use explicit units, labeled timestamps, and unambiguous status terms.
