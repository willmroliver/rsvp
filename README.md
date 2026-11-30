# rsvp

A wedding RSVP site in OCaml: Dream, Tyxml and SQLite, rendered on the server. Conventions are in `AGENTS.md`; deployment is in `deploy/README.md`.

## Develop

Install OCaml 5.5 with opam, then the dependencies:

```sh
opam install . --deps-only --with-test
```

The `Makefile` holds the commands worth remembering:

| Command | What it does |
|---|---|
| `make reseed` | Deletes `data/db.sqlite3` (with its `-wal` and `-shm` files) and fills a fresh one with sample guests and events, printing sign-in links for an admin and two guests. Stop `make dev` first. |
| `make dev` | Runs the site at `http://localhost:8080` against `data/db.sqlite3`, with a secret kept in `data/secret`, rebuilding and restarting on every save. |
| `make check` | Everything CI checks: formatting, the tests and the infra's typecheck, lint and format. It builds in `_build_check`, so it runs alongside `make dev`. |
| `make local` | Runs the production image locally (below). |
| `make local-admin ARGS="…"` | Runs `rsvp-admin` in that local stack. |

`dune test` and `dune fmt` work as usual; `SEED=n dune test` reproduces a test run.

Locally there is no mail token, so every email the site sends (sign-in links, RSVP copies) is written to its log instead, subject, plain text, HTML and attachments: read them in the terminal running `make dev`, or with `docker compose -f deploy/local/compose.json logs app` for `make local`. `deploy/README.md` covers sending for real.

Nor is there an AI token, so a text's page under Translations offers no translation suggestions; `deploy/README.md` covers turning them on.

## Run the production image

```sh
make local
make local-admin ARGS="first_name=Will last_name=Oliver email= mobile="
```

This builds the image that is deployed and runs it as it runs in production: strict configuration, Litestream backing up to `deploy/local/backup`, and a fresh database in `deploy/local/data`. `rsvp-admin` creates the first admin and prints a sign-in link. `deploy/node` runs node in a container; Docker is the only requirement.
