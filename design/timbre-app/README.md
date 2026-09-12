# Timbre App — design canvas

This folder is a [Claude Design](https://claude.ai) canvas export for the
**Timbre** mobile app (iOS + Android) — a music‑guessing / soundtrack voting
party game. It is a design reference, not runnable app code.

## Contents

| Path | What it is |
| --- | --- |
| `Timbre App.dc.html` | The design canvas: mobile screens laid out as artboards (voting flows, dashboard, rules, terms). Open in a browser to view. |
| `support.js` | The Claude Design canvas runtime that renders `.dc.html` (generated; do not edit). |
| `.thumbnail` | WebP cover image for the canvas. |
| `github.md` | Sync log written by Claude Design (screen map + history). |
| `_ds/organic-.../` | The **Organic** design system the screens are built on. |
| `_ds/organic-.../styles.css` | The single source‑of‑truth token sheet + component classes. |
| `_ds/organic-.../readme.md` | The design‑system guide (colour, type, spacing, components, do/don't). |

## The "Organic" design system, in brief

- **Ground / text:** cream `#f5ead8` with near‑black `#201e1d`.
- **Accents:** terracotta `#c67139` (primary) and sage `#7a8a5e` (second voice),
  each with a 100–900 OKLCH tonal ramp.
- **Type:** Caprasimo display headings over Figtree body.
- **Shape:** 16px base radius growing to pill buttons/inputs (`999px`); soft,
  over‑rounded containers; photos passed through the washed (desaturated, lifted)
  treatment.
- **Icons:** Lucide at stroke‑width 2.75.

See `_ds/organic-e4d94f48-795f-405c-90b0-246aa0c22659/readme.md` for the full guide.
