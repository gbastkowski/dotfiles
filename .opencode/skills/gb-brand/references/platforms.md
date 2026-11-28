# Platform adaptations · draft

## Web — implemented reference

Use the bundled CSS variables and semantic HTML component styles. Default to dark
surfaces, normal page scrolling, fluid headings, and reflowing grids. Copy both
CSS files together. There is no dependency on React, Tailwind, or a UI framework.
Use your project's accessible primitives for complex behavior.

## Android — guidance only

Map charcoal/cream, green accents, and amber attention roles to the app's native theme. Preserve native back
navigation, accessibility semantics, system insets, at least 48dp touch targets,
and font scaling. Do not translate rem mechanically into dp/sp; use platform
dimensions and scalable typography. A branded dark theme should not override an
explicit user request for a light or system theme: define and verify that adaptation
before claiming it is supported. No Compose library is shipped.

## Desktop — guidance only

Use the existing Hyprland desktop as the palette source, not a configuration to
silently rewrite. Fresh green carries ordinary selection; vivid orange is a secondary
signature and may remain a focused-window border. Use related, darker green for
positive state and amber for attention, with explicit labels. Generated desktop
theme exports are not shipped yet.
Retain keyboard navigation, native menus, window behavior, focus conventions, and
OS accessibility support. Allow denser data layouts without shrinking essential
text/targets. Do not wrap the website and call native behavior solved. Framework
choice and OS support remain application decisions.

## Presentations — guidance only

The layout/type/motion identity comes from a presentation; the revised colors come
from the desktop with a green primary adaptation. Use warm dark canvas, charcoal panels, green eyebrows, cream
headings, and restrained orange signature details. Enlarge typography for viewing
distance; avoid dashboard-density slides.
One primary message per slide, no dependence on tiny metadata or animation.
Use font fallbacks/embedding only where font licensing and output support permit.
Provide static equivalents for transitions and legible exported handouts.
No slide template or PowerPoint writer is shipped in this release.

## Documents — guidance only

For digital dark covers or callouts, preserve brand surfaces and type contrast.
For print/body pages, use white paper, dark `#161411` body text and charcoal
headings; green/amber/orange accents are fills or small decorative details, not body text
on white. Preserve heading styles, reading order, table headers, page numbers,
and meaningful link text in the actual document format.
Typography should be readable at normal page size, not copied from slide pixels.
Use a document-generation skill for file mechanics. No Word template is shipped.

## Unsupported adaptations

Light application themes, high-contrast native themes, full chart palettes, document
templates, and native component packages require implementation and validation.
Do not present this guidance as proof that those artifacts exist.
