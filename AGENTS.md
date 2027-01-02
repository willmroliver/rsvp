# rsvp

A wedding RSVP site in OCaml: Dream, Tyxml, Petrol/Caqti on SQLite. Server-rendered HTML and CSS.

## Principles

1. **Declarative.** Describe what a thing is and let the code derive how: a handler is a pipeline from source through service to sink, and anything that follows from a type (routes, forms, codecs) is derived from it, not assembled by hand.
2. **No mutation.** No `ref`, mutable fields, arrays or `Hashtbl`. State lives in the database or the request.
3. **Type-driven.** Types should carry as much of the programme's meaning as possible, in as few types as possible, with as few ways as possible to build an invalid value. Meaning left out of the types is invisible to the compiler; but every type is a concept to keep aligned with the others, and types that depend on one another create new ways for the programme to be wrong. So design the types first, and before adding one, look for an existing type that can carry the meaning: a field, a constructor, a type parameter. Add a type only for meaning or an invariant nothing else carries, and reach for the stronger tools (phantom types, `private` and abstract types behind `.mli`, GADTs) only where they rule out a real mistake. An invariant spanning several values is guarded by a proof type that only its owner can produce.
4. **Domain-driven.** `lib/domain` models the business-logic in its own terms; every other layer adapts to it. Dependencies run one way, from boundary concerns to the pure concepts they adapt, and the import graph follows the meaning: a module imports another only when its concepts are defined in terms of the other's.
5. **Parse, don't validate.** Raw input becomes a domain type exactly once, at the boundary (`Wire`, `Proof`). Past that point, nothing re-checks. A check returns what it learned as a type: a refinement (`'a -> 'b option`), never a predicate (`'a -> bool`), whose answer the compiler cannot see and every caller must take on trust. Likewise, a step that changes what a value means changes its type: a `t -> t` gives the compiler no way to tell whether it ran, ran twice or was skipped. Within domain and service logic, split a collection into refined halves (`List.partition_map`) rather than `filter` it: a filter drops the rejected half silently and leaves the kept half's type as it was. At a boundary, filtering is what keeps that logic pure: a query or adapter selects only what the caller asked for, so data arrives already shaped for its use. Control flow branches on structure (variants, options, results, the shape of a list), not on a boolean computed from data a type could carry.
6. **Composition.** Small lawful pieces combined. Every abstraction is indirection the reader pays to follow. It earns its place when its type says what it does, so nobody needs to open it (a polymorphic signature, a law, an invariant the compiler checks), and when it removes repeated logic rather than repeated text: the more polymorphic its type, the less it can do. It costs more than it gains when its type is weaker than the code it replaces (strings or existentials standing in for a library's typed values), when its interface is larger than the code it saves, or when it has one caller.

## Style

- No comments. If code needs one, improve the types or the names. Licence attribution is the only exception.
- Run `dune fmt` before finishing.
- Partial functions (`Option.get`, `Result.get_ok`) only in tests and generators.
- A type opens the longest module path its parts share and names each part relative to it: `User.(id t)`, `Form.((Question.id, Choice.id) Question.t)`. When its parts share none, it opens its own module: `Mail.((id, Localised.id) t)`.
- Define every name once (fields, columns, routes, classes) and reference it everywhere else; never repeat a string literal across definitions. A name may recur within the declaration that defines it, such as a column in its table's key; a `.css` selector or `static/` file named from OCaml is the other exception.

## Naming

- One vocabulary, set by the domain: a concept keeps one name in every layer, from domain type to codec, table, store, service, handler, page, route and class.
- Name a thing by what it is for, not by how it works. Concise names; let local context do the work; labels only where they disambiguate.
- Build names from words the code already has before coining new ones. Every new word is a concept each reader has to learn and map back.
- A codec ends in `_codec`, a decoder that is not a record's `decode` starts with `decode_`, and a field's name is its bare noun (`Wire.Localised.language`). Where a module's own values already take those nouns, its field names are grouped in a `Name` module; a function that builds a field's name from ids ends in `_name` (`response_name user event`).
- Name CRUD as CRUD: services `create`, `list`, `get`, `update`, `delete`; repos `insert`, `list`, `get`, `update`, `delete`; selects after what they select (`of_users`). A domain verb only for an operation that is not CRUD. Group services by resource, so each verb applies to the resource it is named under.

## Clarity

- Code reads top to bottom where it runs.
- Nothing that only renames: no single-use helper that reads as well inline, and no module alias except to shorten a long path used throughout a file. Ports and services are written out in full at each use, so the reader always sees which one is meant.
- Shape data to its use: fetch only what the caller needs and hand each part to its consumer. Repeated lookups, filters or re-derivations of the same fact mean the data was shaped wrong upstream; fix the shape rather than the lookups.
- Embed one entity in another only when it is cheap and most readers of the parent want the child; otherwise pair them at the point of use.

## Layers

Each folder in `lib/` is one library, and its `dune` lists the libraries it may use; with `implicit_transitive_deps false`, naming any other fails the build. Each layer may have its own `AGENTS.md` with rules that apply only there.

- `proof/`, `encoding/`, `port/`, `platform/`: the framework we built for ourselves, with no knowledge of the app; anything that would work unchanged in another app belongs here. `proof/` holds the refinements, `encoding/` codecs and the formats built on them (form fields, listings, iCalendar), `port/` what services and their stores share (`Port.io`, `Port.Error`), and `platform/` the adapters and the UI components, with their styles and icon sprite.
- `domain/`: the business, plus the primitives it is written in. Identity is not a field. An aggregate is one record holding its parts; its field GADT covers only what is edited directly. Text written for guests is a `Text.t Localised.t`: a source text and a translation per other language. An edit in one language makes it the source and the other languages stale (`Localised.update`); `Localised.translate` fills in another.
- `wire/`: codecs between domain records and strings, shared by forms and the database; each record's `decode` stays an explicit `let+ … and+ …` chain.
- `core/`: one service per resource, a functor over only the store signatures it uses.
- `handler/`: errors become responses in one place, `respond`. A handler that needs the configuration takes it as an argument.
- `app/`: the site's routes, configuration and static files (`Path`, `Config`, `Static`). `Path` defines every route once; the platform's own are in `Platform.Http.Route`, included there, its static route given the digest of `static/`. Pages link only through `Path.link`.
- `rsvp/`: the router and the built-in content, wiring the layers together.
- `lang/`: one JSON file per language, named by its tag, holding ICU messages grouped one level deep by area. A key says what its text says: a short text is spelled out (`change_your_rsvp`), a longer one names its intent (`email_with_code_sent`), and a label that names a thing keeps the thing's name (`post_code`). `tools/lang` generates the `Language` and `Lang` libraries from them, failing the build when the files disagree; `dune test` fails on an unused key. A file's `this_language` is its language's own name, generated as `Language.name` rather than into `Lang`, so code that knows only the language can name it. The visitor's language is their choice in the session, else `Accept-Language`, else English.
- `static/`: tokens, reset, element defaults, scripts, fonts and images. Component CSS belongs with its component.

## Constraints

- JavaScript only where HTML and CSS can't do the job, as small scripts in `static/`. Interactivity is otherwise CSS (`:has`, checkbox toggles) and plain form posts.
- Minimal dependencies. Ask before adding one.
- Any change to an established pattern or to a concept's name, and any main design decision, is discussed first. Show the key types before writing the bulk of the code.
- Rules in these files are stated in their general form, in the file and section they apply to: no conversation context, and nothing narrowed to the part of the code where it came up.
- Check claims against working code: a library's capability before ruling it out, and line counts after a simplification (if it grew, find out why before keeping it).

## Tests

- `dune test` runs the hand-rolled harness in `test/` with QCheck2 properties. `SEED=n` reproduces a run; `VERBOSE=1` shows known-bug detail.
- Prefer properties: round-trips, laws, invariants. Don't test what the types guarantee.
- A known bug gets `xfail ~reason`; the run fails if it starts passing.
- When `dune exec -w` is running, give every dune command its own build directory (`DUNE_BUILD_DIR=<dir> dune test`, likewise `dune fmt`), or it waits on the lock.
