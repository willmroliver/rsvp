FROM ocaml/opam:debian-13-ocaml-5.6 AS deps
RUN sudo apt-get update \
 && sudo apt-get install -y --no-install-recommends \
      libev-dev libgmp-dev libsqlite3-dev libssl-dev pkg-config
WORKDIR /home/opam/rsvp
COPY --chown=opam rsvp.opam .ocamlformat ./
RUN opam install --yes --confirm-level=unsafe-yes --deps-only --with-test . \
 && opam install --yes "ocamlformat.$(sed -n 's/^version *= *//p' .ocamlformat)"

FROM deps AS build
COPY --chown=opam . .
RUN opam exec -- dune build @install @fmt \
 && opam exec -- dune test

FROM litestream/litestream:0.5.21 AS litestream

FROM debian:13-slim
RUN apt-get update \
 && apt-get install -y --no-install-recommends ca-certificates libev4t64 libgmp10 libsqlite3-0 libimage-exiftool-perl libssl3t64 netbase sqlite3 \
 && rm -rf /var/lib/apt/lists/* \
 && useradd --system --uid 10001 --home-dir /app rsvp
WORKDIR /app
COPY --from=litestream /usr/local/bin/litestream /usr/local/bin/litestream
COPY --from=build /home/opam/rsvp/_build/default/bin/main.exe /usr/local/bin/rsvp
COPY --from=build /home/opam/rsvp/_build/default/bin/admin.exe /usr/local/bin/rsvp-admin
RUN mkdir /data && chown rsvp /data
USER rsvp
EXPOSE 8080
CMD ["rsvp"]
