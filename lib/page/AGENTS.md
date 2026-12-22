# Pages and styles

These rules apply to every page, component and stylesheet: `lib/page/`, `lib/platform/ui/` and the stylesheets in `static/`.

## Text

- Every user-facing string is a key in `lang/`, read from `ctx.lang` in pages and from `Words.t` in `platform/ui`; a page never holds literal text. Localised text is shown with `Text.local ctx.lang.language`.

## Styles

- A styled module has one `name.css` beside it. Each top-level rule is a single class, `.name` or `.name-part`, with everything else nested inside it. OCaml refers to classes only through the generated `Css` modules: the platform's, and the pages', which includes it.
- Components have variants through `data-` attributes, not extra classes.
- An icon is a symbol in `platform/ui/icons.svg`, named by `Icon.t` and drawn in the text colour. An image with colours of its own is a file in `static/`, shown with `<img>`.

## Visual design

Letterpress: ink on paper. Traditional through type and ornament, modern through restraint.

- **Type.** Lora for body text; Cormorant Garamond for headings and the brand (italic). Small, letter-spaced capitals for navigation, labels, table headers and buttons. No script fonts.
- **Colour.** The forget-me-not palette, used flat through the roles in `colour.css`. Blue is ink and action; gold is only for hairline rules, ornaments and the current-page underline. The `--petal` gradient appears only on selected choice tiles. No gradient text or buttons. Art keeps its own colours, and where it fills the screen, its own paper and ink (`--print`, `--print-ink`).
- **Shape.** Corners of 2–6px, no pills. Hairline borders rather than shadows.
- **Guest pages.** Centred titles over the ❦ ornament, the faint static `--wash`, art fixed behind the content, a frosted sticky header. A journey's actions ride a frosted bar stuck to the foot of the window, so they keep one place on every step.
- **Admin pages.** Plain paper, compact titles with actions on the same row, dense hairline tables with actions right-aligned.
- **Links.** A thing's name is the link to it; no separate icon-only "view" buttons.
- **Trails.** A page below another shows its trail of ancestors. On admin pages the trail ends in the page's title, as one row; on guest pages it sits above the centred title.
- **Context.** A page reached from a list carries that list in its address, as a typed query value, and the value sets its trail and its previous and next. Links within the page pass it on. Reached without one, or with one that no longer holds it, the page falls back to its default.
- **Buttons.** Tones via `--tone` (`.danger`); `.quiet` for secondary actions. Destructive actions are quiet until confirmed through a CSS toggle (`Delete`). A form's primary submit ends in its arrow; every other action carries an icon for what it does, before its label, or after it for an action that moves onward, and an action has the same icon wherever it appears. Small tools that act on a thing in place, such as moving it, show their icon alone, named by `aria-label` and `title`. Actions too many to show as buttons open from a menu button as a popover anchored to it, grouped under legends.
- **Feedback.** A notice after each action; on invalid input, a summary above the form and a message on each field, worded per widget. The server validates every form (`novalidate`); `required` marks only what a widget's type requires, so CSS can follow progress.
- **Motion.** A short fade-up on load and a spring pop on ticking a choice. A journey of steps slides between its pages, forwards or back, through view transitions; other pages change instantly. Art moves only to arrive or to leave. Nothing loops, and every motion has a reduced-motion form.
