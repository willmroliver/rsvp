# rsvp

A wedding RSVP site in OCaml: Dream, Tyxml, Petrol/Caqti on SQLite. Server-rendered, no JavaScript.

## Principles

1. **Declarative.** Say what, not how. Handlers are pipelines (`In.form @@ pipe decode core @@ Out.redirect route`); routes, forms and tables are derived from types, not hand-assembled.
2. **No mutation.** No `ref`, mutable fields, arrays or `Hashtbl`. State lives in the database or the request.
3. **Type-driven.** Types should carry as much of the programme's meaning as possible, in as few types as possible. Meaning left out of the types is invisible to the compiler; but every type is a concept to keep aligned with the others, and types that depend on one another create new ways for the programme to be wrong. So design the types first, and before adding one, look for an existing type that can carry the meaning: a field, a constructor, a type parameter. Add a type only for meaning or an invariant nothing else carries, and reach for the stronger tools (phantom types, `private` and abstract types behind `.mli`, GADTs) only where they rule out a real mistake. An invariant spanning several values is guarded by a proof type that only its owner can produce.
4. **Domain-driven.** `lib/domain` models the business-logic in its own terms; every other layer adapts to it.
5. **Parse, don't validate.** Raw input becomes a domain type exactly once, at the boundary (`Wire`, `Platform.Proof`). Past that point, nothing re-checks.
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

- `platform/`: framework we built for ourselves, with no knowledge of the app; anything that would work unchanged in another app belongs here.
  - `proof/`: refinements: `Strings` (phantom tags), `Ints.Bounded` (generative functor), `Lists.non_empty`.
  - `encoding/`: `Codec` pairs, `Decode` (applicative `let+`/`and+`), `Error`, and `Field` combinators with `Field.GADT.Make`, which derives encoders and field decoders from a record's field GADT.
  - `service/`: `Error`, `Port` (`io`, `Context`), `Listing` (paging and its codec).
  - `auth/`: `Secret`, `Signed` (an id signed under a purpose) and `Session` (who is signed in, through which link, kept in a cookie).
  - `http/`: `Route`, typed routes and their links.
  - `ui/`: components, with variants via `data-` attributes; `Icon.t`; `Forms`; and the form framework: `Entry` (a form's values and errors), `Widget`, `Section`, `Spec.Make` (derives `inputs`, `display`, `details`, `prefill` and table cells from a record's labels and widgets), `Panel`, `Editor`, `Delete`, `Pager`.
- `domain/`: the business, plus the primitives it is written in (`Text`, `Contact`, `Calendar`). Each record is its module's `t`, parameterised by identity (`'id User.t`), where `draft = unit` means unsaved. Each record has a GADT of its data fields (`_ field`, `Any`, `all`, `get`); identity is not a field. An aggregate is one record holding its parts (a household's users, an event's forms, a form's questions); the GADT covers only what is edited directly.
- `wire/`: codecs between domain records and strings, used by both forms and the database; each record's `decode` stays an explicit `let+ … and+ …` chain.
- `core/`: services as functors over a `Context` and the store signatures in `Core.Stores` (one per aggregate). Services depend only on those signatures.
- `persistence/sqlite3/`: `Sql` runs Petrol queries (`exec`, `find`, `collect`, `transaction`, `one_of`, `maybe`). `table/` holds one schema per table and nothing else. `repo/` has one module per table (singular: its `select`, `decode`, `values` shared by `insert` and `update`, and plainly named queries written out in Petrol) and one per store signature that needs more than one table (plural: aggregates and multi-table transactions). Load by relation, never one query per parent: an aggregate's parts come in one query per table for all loaded parents and are grouped by key; a link table joins to its far entity (alias the joined columns with `Expr.as_`); a reference to another aggregate is matched against that aggregate, loaded once. Column names come from the wire model when it names the field, and are written inline otherwise.
- `handler/`: `In` sources, `pipe ?invalid decode core out`, `Out` sinks. Errors become responses in one place, `respond`.
- `page/`: pure functions `… -> Context.t -> Tyxml.Html.doc`; labels, widgets and display text, one module per record in `page/record`.
- Styles: a styled module has one `name.css` beside it. Each top-level rule is a single class, `.name` or `.name-part`, with everything else nested inside it. `tools/embed` compiles every `.css` under `lib/` into the generated `Css` module (`Css.name`, `Css.name_part`, `Css.cls`), failing the build on any other top-level selector or a duplicate class; `Css.all` is the stylesheet.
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
