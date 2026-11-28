# rsvp

A wedding RSVP site in OCaml: Dream, Tyxml, Petrol/Caqti on SQLite. Server-rendered, no JavaScript.

## Principles

1. **Declarative.** Say what, not how. Handlers are pipelines (`In.form @@ pipe decode core @@ Out.redirect route`); routes, forms and tables are derived from types, not hand-assembled.
2. **No mutation.** No `ref`, mutable fields, arrays or `Hashtbl`. State lives in the database or the request.
3. **Type-driven.** Design the types first and let them carry the invariants: phantom types, `private` and abstract types behind `.mli`, GADTs. An invariant spanning several values is guarded by a proof type that only its owner can produce.
4. **Domain-driven.** `lib/domain` models the business-logic in its own terms; every other layer adapts to it.
5. **Parse, don't validate.** Raw input becomes a domain type exactly once, at the boundary (`Wire`, `Proof`). Past that point, nothing re-checks.
6. **Composition.** Small lawful pieces combined: codec combinators, applicative `let+`/`and+`, functors over ports, `Lists.non_empty`.

## Style

- No comments. If code needs one, improve the types or the names. Licence attribution is the only exception.
- Concise names; let local context do the work. Labels only where they disambiguate.
- One word per concept, used the same in every layer. Name a thing by what it is for, not by how it works.
- `ocamlformat` default profile.
- Match the surrounding code: `open` at the top, `|>` and `@@` pipelines, `Option.fold ~none ~some`, explicit `type a.` for GADT functions.
- Partial functions (`Option.get`, `Result.get_ok`) only in tests and generators.
- Define every name once (fields, columns, routes, classes) and reference it everywhere else; never repeat a string literal. The exception is a selector in a `.css` file that needs a name defined in OCaml; a test pins each such name to its definition.

## Layers

- `proof/`: refinements: `Strings` (phantom tags), `Ints.Bounded` (generative functor), `Lists.non_empty`.
- `domain/`: records parameterised by identity, `'id guest`, where `draft = unit` means unsaved. Each record has a GADT of its data fields (`_ field`, `Any`, `all`, `get`); identity is not a field. An aggregate is one record holding its parts (a household's guests, a form's questions); the GADT covers only what is edited directly.
- `wire/`: codecs between domain and strings, used by both forms and the database. `Basic.GADT.Make` derives encoders and field decoders; each record's `decode` stays an explicit `let+ … and+ …` chain.
- `core/`: services as functors over a `Context` and a repository signature. `Core.Common.Error` is the error type below the wire.
- `persistence/sqlite3/`: Petrol tables; rows decode through the wire decoders. An aggregate's tables and its repository share one module. Generic CRUD comes from `Db.Common.Crud`.
- `handler/`: `In` sources, `pipe ?invalid decode core out`, `Out` sinks. Errors become responses in one place, `respond`.
- `page/`: pure functions `… -> Context.t -> Tyxml.Html.doc`. Labels, widgets and display text are page concerns, one module per record in `page/record`; `Spec.Make` derives `inputs`, `display`, `details`, `prefill` and table cells from them. `Common.Entry` is what a form holds: its values and any errors.
- `html/`: components; variants via `data-` attributes; `Icon.t`; `Forms`.
- Styles: a styled module has one `name.css` beside it. Each top-level rule is a single class, `.name` or `.name-part`, with everything else nested inside it. `tools/embed` compiles every `.css` under `lib/` into the generated `Css` module (`Css.name`, `Css.name_part`), failing the build on any other top-level selector or a duplicate class; `Css.all` is the stylesheet.
- `path.ml`: every route, defined once as a typed `route`; pages link only through `Path.link`.
- `static/`: tokens, reset and element defaults only. Component CSS belongs with its component.

## Constraints

- JavaScript only where HTML and CSS can't do the job, as small scripts in `static/`. Interactivity is otherwise CSS (`:has`, checkbox toggles) and plain form posts.
- Minimal dependencies. Ask before adding one.
- Any change to an established pattern, and any main design decision, is discussed first. Show the key types before writing the bulk of the code.
- Rules in this file are stated in their general form, in the section they apply to: no conversation context, and nothing narrowed to the part of the code where it came up.

## Visual design

Letterpress: ink on paper. Traditional through type and ornament, modern through restraint.

- **Type.** Lora for body text; Cormorant Garamond for headings and the brand (italic). Small, letter-spaced capitals for navigation, labels, table headers and buttons. No script fonts.
- **Colour.** The forget-me-not palette, used flat through the roles in `colour.css`. Blue is ink and action; gold is only for hairline rules, ornaments and the current-page underline. The `--petal` gradient appears only on selected choice tiles. No gradient text or buttons.
- **Shape.** Corners of 2–6px, no pills. Hairline borders rather than shadows.
- **Guest pages.** Centred titles over the ❦ ornament, the faint static `--wash`, a frosted sticky header.
- **Admin pages.** Plain paper, compact titles with actions on the same row, dense hairline tables with actions right-aligned.
- **Links.** A thing's name is the link to it; no separate icon-only "view" buttons.
- **Buttons.** Tones via `--tone` (`.accent`, `.danger`, …); `.quiet` for secondary actions. Destructive actions are quiet until confirmed through a CSS toggle (`Confirm`).
- **Feedback.** A notice after each action; on invalid input, a summary above the form and a message on each field, worded per widget.
- **Motion.** A short fade-up on load and a spring pop on ticking a choice. Nothing loops.

## Tests

- `dune test` runs the hand-rolled harness in `test/` with QCheck2 properties. `SEED=n` reproduces a run; `VERBOSE=1` shows known-bug detail.
- Prefer properties: round-trips, laws, invariants. Be honest about where the type system already does the work.
- A known bug gets `xfail ~reason`; the run fails if it starts passing.
- When `dune exec -w` is running, build elsewhere: `DUNE_BUILD_DIR=<dir> dune test`.
