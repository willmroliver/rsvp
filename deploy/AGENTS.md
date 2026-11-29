# deploy

Infrastructure and delivery for rsvp, in TypeScript: a Pulumi program for DigitalOcean and Cloudflare, the production image and the workflows. The root `AGENTS.md` applies here in full; this file states only how it applies to TypeScript and to infrastructure.

## Layers

Dependencies run from the boundaries to the site, never back.

- `infra/site.ts`: the site in its own terms: its stacks and their hostnames, its port, paths and services, the `Target` it runs on, and `files`, the pure function from a target to the files its host runs. It imports no package, so the local target needs no Pulumi, tokens or network.
- `infra/digitalocean.ts`, `infra/cloudflare.ts`: one module per provider, and the only module that imports it. Each exports functions that declare resources and return a readonly record of what the composition needs. Providers never import each other.
- `infra/index.ts`: the composition root for the cloud: parses the stack, reads config, calls each provider, joins their outputs into `files`, and exports what CI needs (`url`, `ssh`, `files`).
- `infra/local.ts`: the composition root for the local target: writes `files` for a local target to `local/`.
- `infra/platform/`: helpers with no knowledge of the site, if any are needed.

## TypeScript

- `const` only; `readonly` fields and `readonly T[]`; no `let`, loops, `push`, `splice`, `Object.assign` or `delete`. Build collections with `map`, `flatMap` and `Object.fromEntries`.
- No classes of our own. Pulumi's resource classes are instantiated, never extended or wrapped in a `ComponentResource`.
- Reuse the providers' types (`digitalocean.Region`, `digitalocean.DropletSlug`) before adding one. Derive a type from the one that defines it (`Extract<Target, { kind: "cloud" }>["bucket"]`) rather than writing it twice.
- No `as`, `!`, `any` or `config.requireObject<T>`: each asserts a type without checking it. Narrow with discriminated unions.
- A value inside an `Output` is read only through `apply`, `pulumi.output` or `pulumi.interpolate`. Pure functions take plain values and are lifted into `Output`s at the composition root.
- Stack config holds only secrets; everything else is a typed constant.
- Sources are ES modules that Node runs directly by stripping types: relative imports name the `.ts` file, and only erasable syntax is allowed.
- `npm run check` enforces the above with `tsc` (`strict`, `noUncheckedIndexedAccess`, `exactOptionalPropertyTypes`, `erasableSyntaxOnly`), ESLint (`typescript-eslint` strict type-checked, `eslint-plugin-functional`) and Prettier defaults. No comments.

## Infrastructure

- Every resource is declared in `infra/`. Nothing is created by hand in a console except the provider tokens that let the program run.
- A resource's name is part of the state: renaming it replaces the resource. Use `aliases` when a rename is intended. Resources holding data are protected.
- A name defined elsewhere (an environment variable of the app, Litestream or cloudflared; the `/health` route) is referenced here, not redefined. The app fails at startup when a variable is missing, so a mismatch fails the smoke check.
- The app's `SECRET` signs every sign-in link, including printed ones. It is never rotated.
- What runs in the cloud runs locally from the same image and the same `files`; only the `Target` differs.
- Workflows read what they need from stack outputs rather than repeating it, and pin every action to a commit.
- Costs stay flat: no usage-billed service without discussion.
- Minimal dependencies: Pulumi, its providers, TypeScript, ESLint and Prettier. Ask before adding another.
- Node and npm run only in a container, through `deploy/node`; nothing from npm is installed on the host.
