.PHONY: dev test reseed local local-admin check

DB = data/db.sqlite3
LOCAL = docker compose -f deploy/local/compose.json

dev:
	dune exec -w bin/dev.exe

test:
	dune test -w

reseed:
	rm -f $(DB) $(DB)-wal $(DB)-shm
	dune exec bin/seed.exe

local:
	deploy/node node local.ts
	$(LOCAL) up --build

local-admin:
	$(LOCAL) exec app rsvp-admin $(ARGS)

check:
	DUNE_BUILD_DIR=_build_check dune build @fmt
	DUNE_BUILD_DIR=_build_check dune test
	deploy/node sh -c 'npm install --no-audit --no-fund --silent && npm run check'
