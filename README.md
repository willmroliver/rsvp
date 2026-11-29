# rsvp

A wedding RSVP site in OCaml: Dream, Tyxml and SQLite, rendered on the server. Conventions are in `AGENTS.md`; deployment is in `deploy/README.md`.

## Develop

Install OCaml 5.5 with opam, then the dependencies:

```sh
opam install . --deps-only --with-test
```

Run the site against `data/db.sqlite3`, with a secret kept in `data/secret`:

```sh
dune exec bin/seed.exe
dune exec -w bin/dev.exe
```

`seed` fills an empty database with sample guests and events and prints sign-in links for an admin and two guests. The site answers at `http://localhost:8080`.

```sh
dune test
dune fmt
```

`dune test` runs the property tests; `SEED=n` reproduces a run. When `dune exec -w` is running, build elsewhere with `DUNE_BUILD_DIR=<dir> dune test`.

## Run the production image

```sh
deploy/node node local.ts
docker compose -f deploy/local/compose.json up --build
docker compose -f deploy/local/compose.json exec app rsvp-admin first_name=Will last_name=Oliver email= mobile=
```

This builds the image that is deployed and runs it as it runs in production: strict configuration, Litestream backing up to `deploy/local/backup`, and a fresh database in `deploy/local/data`. `rsvp-admin` creates the first admin and prints a sign-in link. `deploy/node` runs node in a container; Docker is the only requirement.
