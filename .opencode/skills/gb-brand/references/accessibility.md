# Accessibility and verification

Target WCAG 2.2 AA in consuming products; this reference is not a compliance certificate.

- Normal text: at least 4.5:1; large text: 3:1.
- Required control boundaries, graphical progress, and focus: at least 3:1
  against adjacent colors. Quiet card borders are decorative, not control outlines.
- Pair every status with text; do not encode state by green/amber/error alone.
  Brand green and success green have related hues, so selection and positive
  outcomes need explicit labels rather than a shade distinction alone.
  Original orange/terracotta are not normal-text colors on all supported surfaces;
  use the readable semantic error adaptation for failures.
- Keep a logical heading sequence, native semantics, visible form labels, and names
  for icon controls/progress. Link hints and errors programmatically.
- Keyboard: Tab/Shift+Tab, Enter/Space where native, Escape for modal dismissal.
  Don't make essential actions hover-only. Focus stays visible and unobscured.
- At 320 CSS px, content reflows without page-wide horizontal scrolling. A data
  table may scroll in its own labeled region. Test 200% zoom and long text.
- Use comfortable 44px control targets by default. Do not reduce readability to
  fit more information. Native Android targets should be at least 48dp.
- Honor `prefers-reduced-motion`. Nonessential animation must stop; status remains
  understandable without motion. Avoid flashing, shimmer, and endless pulsing.
- Show unknown/stale/missing values honestly. A screen reader should receive the
  same state and units as a sighted reader.
- Newly changed urgent errors may be alerts. Routine updates should be grouped
  and announced sparingly; never put the entire page in a live region.
- Consider `forced-colors`: retain native progress/controls and explicit text,
  preserve focus, and do not remove user-agent high-contrast adjustments.

The automated checker verifies a finite set of contrast pairs, token resolution,
generated-file consistency, and local links. It does not assess every combination,
screen-reader announcements, actual focus order, or native platform accessibility.
These need browser/manual checks in the consuming product.
