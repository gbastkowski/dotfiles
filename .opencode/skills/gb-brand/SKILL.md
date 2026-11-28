---
name: gb-brand
description: Apply Gunnar Bastkowski's personal brand to websites, web apps, Android and desktop interfaces, presentations, and documents. Use for branded UI creation, styling, component design, design-system questions, or visual reviews, including dashboard cards, machine/task states, progress, tables, and detail panels. Supplies design rules and assets, not monitoring integrations or application architecture. Do not override another client's brand or apply this to unrelated backend work.
metadata:
  author: Gunnar Bastkowski
  version: "0.2.0"
---

# GB brand

## Workflow

1. Identify the requested medium and deliverable. Stay within it: a request for a
   component or design rule is not permission to build a dashboard or backend.
   If an existing project has another brand, ask before replacing its identity.
2. Read [foundations](references/foundations.md). For interfaces also read
   [components](references/components.md) and [accessibility](references/accessibility.md).
3. Read the relevant [platform guidance](references/platforms.md). Web is the first
   implemented medium; other platforms currently have guidance, not native packages.
4. Inspect existing project components before introducing new ones. Prefer applying
   semantic tokens to established accessible primitives over rebuilding behavior.
5. Use [canonical tokens](assets/tokens.json). For web, reuse
   [generated variables](assets/tokens.css) and [reference styles](assets/web.css)
   together; `web.css` imports `tokens.css` from the same directory.
   When translating to another platform, preserve semantic roles rather than copying
   CSS units or hard-coding a second brand palette.
6. Implement only the requested artifact. Keep machine health, task lifecycle, and
   data freshness separate. Represent unknown progress honestly. Fixture data is
   fictional and labeled; no private-network discovery is part of this skill.
7. Verify relevant contrast pairs, keyboard/focus, responsive layout, labels, data
   freshness, and reduced motion. Visually inspect the artifact when tools permit.
   Distinguish measured checks from assumptions and checks not performed.

## Visual signature

Use a warm dark canvas, charcoal boxes, cream type, warm secondary labels, and
fresh green emphasis with a restrained Hyprland-orange signature. Use a related,
darker green for positive outcomes and quiet blue-gray for informational/running work. Brand green
does not imply success; explicit labels distinguish selection from outcome.
Use amber-orange for interaction highlights and lighter amber for attention and
keyboard focus; a hover is not a warning. Vivid signature orange is for
decorative emphasis or borders, not normal text on charcoal surfaces. Favor confident headings,
restrained uppercase eyebrows, monospace technical values, and generous grouping.
Typography starts with Arial/Helvetica; a new font is not necessary to reproduce
the source's hierarchy.

Use subtly rounded, bordered panels (8px cards, 6px nested surfaces, 4px controls
and badges) rather than large curves, pills, gradients, glass, glow, neon decoration,
or an unrelated default template. Keep useful information visible; transitions
explain changes rather than conceal them.

Do not copy the presentation's giant zoomable canvas into applications.

## Scope and conflicts

- Honor explicit project requirements and platform conventions. Surface conflicts
  with this brand rather than quietly changing the user's request.
- Use document/presentation creation skills for their file-format mechanics when
  available; this skill supplies the visual language, not a competing file writer.
- Do not add collectors, APIs, authentication, live polling, or deployment because
  an example mentions status. Those are separate application decisions.
- Do not claim full WCAG compliance, native component support, or tested harness
  compatibility from the presence of these files.
- Keep the lighter terracotta error adaptation, information color, and non-web
  adaptations identified as draft proposals.

## Review output

Report the artifact and changed files, then material deviations or open decisions.
For design reviews, group findings into requirements (accessibility/truthful state),
brand defaults (palette/type/layout), and contextual choices. Explain why a deviation
matters rather than treating every preference as an accessibility failure.
