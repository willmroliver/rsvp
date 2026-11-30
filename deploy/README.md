# deploy

How the rsvp site runs in production at `https://wedding.willoliver.io`, with a copy for trying changes at `https://wedding-dev.willoliver.io`: a Pulumi program in TypeScript for DigitalOcean and Cloudflare, the production image, and the GitHub Actions pipeline that ships it. Workflows live in `.github/workflows`, where GitHub requires them. Conventions are in `AGENTS.md`.

Status: the image and the local target run; nothing is provisioned yet.

## Architecture

```
guest --https--> Cloudflare: DNS, TLS, edge cache, tunnel
                     |
                     | outbound tunnel; the droplet opens no web ports
                     v
            Droplet (fra1, s-1vcpu-1gb, Ubuntu 24.04, Docker Compose)
              app      rsvp under litestream, port 8080
              tunnel   cloudflared
                     |
            Volume at /mnt/data: db.sqlite3  --litestream-->  Spaces bucket
```

- **Region.** Frankfurt sits between the guests in the UK and in Italy.
- **State.** The SQLite database sits on a block volume, so it survives the droplet being replaced. Litestream wraps the app: it restores the database when the volume is empty and streams every change to the bucket. The droplet's key can write and delete in the bucket, so the bucket is versioned: an overwrite or a delete keeps the previous version for 30 days, then a lifecycle rule removes it.
- **Host.** Disposable. Cloud-init installs Docker, mounts the volume and creates a `deploy` user; the next deploy brings the services back. SSH is the only open port, key-only, no root login. Security updates install unattended, and when one needs a reboot, such as a new kernel, the droplet restarts at 04:00 UTC; Docker waits for the volume to be mounted and brings the services back.
- **Containers.** Both services run with a read-only root filesystem, no Linux capabilities and `no-new-privileges`, locally too. The app writes only to the database at `/data` and to a `tmpfs` at `/tmp`, where SQLite keeps its temporary files; `sqlite3` and `rsvp-admin`, run through `docker compose exec`, work within the same limits.
- **Edge.** Cloudflare terminates TLS close to each guest over HTTP/3, sends 103 Early Hints, and serves static assets from its cache according to the app's `Cache-Control` headers. Pages are personal, so HTML is never cached; it travels the tunnel to Frankfurt. The app sets its own `Content-Security-Policy`, `Referrer-Policy` and `Permissions-Policy` on every response, locally too; Cloudflare adds HSTS and `nosniff`.
- **Certificates.** None to manage. Cloudflare's Universal SSL certificate covers `willoliver.io` and `*.willoliver.io` and is issued and renewed by Cloudflare; `infra/cloudflare.ts` pins it on, with SSL mode Full (strict), HTTPS only, HSTS and TLS 1.2 or later. Between Cloudflare and the droplet, the tunnel is encrypted by `cloudflared` itself, so the origin holds no certificate and opens no web port.

## Secrets

- **Provider tokens** (DigitalOcean, Cloudflare, Pulumi): GitHub environments and your shell. Never in the repo.
- **The app's `SECRET`**: a Pulumi config secret. It signs every sign-in link, including the ones printed as QR codes, so it must never change. Keep a copy in a password manager.
- **Everything else**: created by Pulumi and read by CI from stack outputs. This covers the deploy SSH key, the droplet's SSH host key (so CI pins it instead of trusting on first use), the tunnel token and the bucket key.

## Layout

```
deploy/
  Dockerfile         deps, build (with format check and tests) and runtime stages; context is the repo root
  node               runs node or npm in a container: deploy/node npm run check
  infra/
    site.ts          the site in its own terms: stacks, Target and files; no Pulumi imports
    digitalocean.ts  droplet, volume, firewall, SSH keys, bucket, project
    cloudflare.ts    zone settings, certificates, tiered cache, tunnel, DNS
    index.ts         cloud composition root: exports url, ssh and the host's files
    local.ts         local composition root: writes local/
  local/             generated and ignored: the local target's files, data and backups
.github/
  dependabot.yml     weekly grouped updates of the actions, infra packages and base images
  workflows/
    ci.yml           every push and pull request
    deploy.yml       after ci passes on main or dev, one run at a time per branch
```

The host's files (`compose.json`, `app.env`, `tunnel.env`, `litestream.yml`) come from one pure function, `files`, so ports, paths and service names are defined once.

## Running it locally

The local target runs the production image with the same `files`, except that the app publishes port 8080 instead of using a tunnel, and Litestream replicates to `local/backup` instead of the bucket.

Node and npm only ever run in a container: `deploy/node <command>` runs the command in `node:24-slim` with the repo mounted and `node_modules` kept in a Docker volume, so no package touches your machine. From the repo root:

```sh
make local
make local-admin ARGS="first_name=Will last_name=Oliver email= mobile= language=en-GB"
```

`make local` runs `local.ts`, which writes `deploy/local/`, then compose builds the production image and starts it. The site answers at `http://localhost:8080`, and `rsvp-admin` prints a local sign-in link. `/health` reports whether the database answers. `make check` includes the infra's typecheck, lint and format check.

To rehearse disaster recovery, stop it, delete `deploy/local/data` and start it again: Litestream restores the database from `local/backup` before the app starts. CI runs this same target as a smoke test on every push.

## Pipeline

- **ci**: build the image (its build stage runs `dune build`, the format check and `dune test`), with layers cached in GitHub Actions; run the local target and request `/health`. On a push to `main` or `dev`, also save the tested image, tagged with the commit, as a gzipped `docker save` in a workflow artifact kept for three days. Infra gets `npm run check` (types, lint, format). Pull requests from this repository also get `pulumi preview` with read-only tokens, except Dependabot's, whose runs get no secrets.
- **deploy**: after ci passes on `main` (stack `prod`, environment `production`) or `dev` (stack `dev`, also environment `production`): download the image from that ci run, so it is built once and no registry is needed; `pulumi up`; wait for cloud-init; stream the image to `docker load` on the host; write the host's files from stack outputs and the tag to `.env`; `docker compose up`; prune images older than a week; request `/health` through Cloudflare and report the time to first byte. Every SSH call shares one connection (`ControlMaster`), pinned to the host key from the stack outputs.

GitHub runs `deploy.yml` from `main` whichever branch ci ran on, so a push to `dev` cannot change what runs with the production tokens; a change to `deploy.yml` takes effect only once it reaches `main`, while `ci.yml` and the infra run from the pushed commit. A deploy needs the image its ci run uploaded, so a branch must carry a `ci.yml` that uploads it before it deploys with a `deploy.yml` that downloads it: push such a change to `dev` first, then merge it to `main`.

To roll back, write an earlier commit's tag to `~/rsvp/.env` on the host and run `docker compose -f compose.json up --detach`, or re-run that commit's ci run, which builds and deploys it again. Re-running a deploy alone works while its ci run's image is kept.

## Updates

- **Cloud-init.** It runs only when a droplet is created, so a change to it in `infra/digitalocean.ts`, or to `admins`, replaces the droplet on the next deploy: the site is down for a few minutes while the new one boots and installs Docker, and its IP address changes (CI reads it from the stack outputs; update your own `known_hosts` and `~/.ssh/config` as in step 4 of the setup). The data stays on the volume, and the host keys stay the ones Pulumi generated.
- **Dependencies.** Dependabot opens one pull request a week per ecosystem for the workflows' actions, the infra's npm packages and the base images in `Dockerfile`. It cannot see the `cloudflared` image tag in `infra/site.ts`; bump that by hand from its [releases](https://github.com/cloudflare/cloudflared/releases).

## One-time setup

1. **Tokens.**
   - DigitalOcean: a full-access token for `production` and a read-only token for `preview`.
   - Cloudflare: for `production`, a token limited to the `willoliver.io` zone with Zone Read, DNS Edit, Zone Settings Edit, Cache Settings Edit and SSL and Certificates Edit, plus Account Cloudflare Tunnel Edit. For `preview`, the same permissions at Read. If a run reports a missing permission, add the one it names.
   - Pulumi: a personal access token from Pulumi Cloud.
2. **Stack.** These commands need only the Pulumi CLI (`brew install pulumi/tap/pulumi`); the program itself runs in CI.

   ```sh
   cd deploy/infra
   pulumi login
   pulumi stack init prod
   pulumi config set --secret secret "$(openssl rand -base64 32 | tr '+/' '-_' | tr -d '=')"
   pulumi config get secret
   ```

   Save the printed secret in your password manager, then commit `Pulumi.prod.yaml` (the value in it is encrypted).

3. **GitHub environments.** `production` is usable only from `main`:

   ```sh
   gh api -X PUT repos/willmroliver/rsvp/environments/production \
     -F 'deployment_branch_policy[protected_branches]=false' \
     -F 'deployment_branch_policy[custom_branch_policies]=true'
   gh api -X POST repos/willmroliver/rsvp/environments/production/deployment-branch-policies -f name=main
   gh api -X PUT repos/willmroliver/rsvp/environments/preview
   for name in PULUMI_ACCESS_TOKEN DIGITALOCEAN_TOKEN CLOUDFLARE_API_TOKEN; do
     gh secret set "$name" --env production
     gh secret set "$name" --env preview
   done
   ```

4. **Your own access.** Use the Droplet Console: in the DigitalOcean control panel, open the droplet, then Access, then Launch Droplet Console, and log in as `deploy`. It is authenticated by your DigitalOcean account (turn on two-factor authentication), so there is no key to keep. The deploy key belongs to CI only.

   If you also want a terminal on your own machine, give yourself a key used for nothing else, protected by a passphrase kept in the macOS keychain:

   ```sh
   ssh-keygen -t ed25519 -f ~/.ssh/id_rsvp -C rsvp
   ssh-add --apple-use-keychain ~/.ssh/id_rsvp
   cat ~/.ssh/id_rsvp.pub
   ```

   Paste the printed line into `admins` in `infra/site.ts` and commit it before the first deploy: keys are installed by cloud-init, so adding one later replaces the droplet (the data survives on the volume, but the site is down for a few minutes). After a deploy, trust the host key that Pulumi generated and add a shortcut:

   ```sh
   cd deploy/infra
   pulumi stack output ssh --show-secrets --json | jq -r .known >> ~/.ssh/known_hosts
   printf 'Host rsvp\n  HostName %s\n  User deploy\n  IdentityFile ~/.ssh/id_rsvp\n' \
     "$(pulumi stack output ssh --show-secrets --json | jq -r .host)" >> ~/.ssh/config
   ```

   `ssh rsvp` then signs you in. Re-run both after the droplet is replaced, removing the old lines first.
5. **First admin.** After the first deploy, sign yourself in from the host:

   ```sh
   ssh rsvp
   cd rsvp && docker compose -f compose.json exec app rsvp-admin first_name=Will last_name=Oliver email= mobile= language=en-GB
   ```

   `rsvp-admin` takes the fields of the new-household form (every field must be present; leave optional ones empty) and prints your sign-in link. It refuses once an admin exists; run it with no arguments at any time to print the admins' links. Add the rest of your household from the admin pages.

## Admin passkeys

On both sites, admin pages need a passkey as well as the sign-in link: an admin registers one on their first visit and verifies with it after that. If an admin loses theirs, another admin resets it with **Reset passkeys** on that admin's card, and their next visit registers a new one. If no admin can get in, open the Droplet Console as in step 4 and delete that admin's passkeys. `sqlite3` runs inside the app's container, as the user that owns the database:

```sh
cd /home/deploy/rsvp && docker compose -f compose.json exec app sqlite3 /data/db.sqlite3 \
  "delete from passkey where user_id = (select id from user where first_name = 'Will' and last_name = 'Oliver')"
```

## Dev environment

Stack `dev` serves `https://wedding-dev.willoliver.io` from the `dev` branch, on its own droplet, volume, bucket and tunnel, with the same image and the same strict configuration but its own `SECRET`. It starts empty, like production. The hostname is a single label under the zone because Universal SSL covers only one level of subdomain. Zone-wide settings (TLS, HTTP/3, tiered cache) are managed by `prod` alone and apply to dev too.

1. **Stack.**

   ```sh
   cd deploy/infra
   pulumi stack init dev
   pulumi config set --secret secret "$(openssl rand -base64 32 | tr '+/' '-_' | tr -d '=')"
   pulumi config get secret
   ```

   Save the printed secret in your password manager, then commit `Pulumi.dev.yaml`.

2. **GitHub.** Nothing to set up: dev deploys use the `production` environment's tokens. Deploys run on `workflow_run`, whose ref is always the default branch, so the environment's `main`-only rule admits them; the branch that ci ran on chooses the stack.

3. **Deploy.** Create and push the branch; each push to it deploys once ci passes:

   ```sh
   git switch -c dev
   git push -u origin dev
   ```

4. **First admin.** Open the Droplet Console of the droplet in project `rsvp-dev`, log in as `deploy`, and run:

   ```sh
   cd rsvp && docker compose -f compose.json exec app rsvp-admin first_name=Will last_name=Oliver email= mobile= language=en-GB
   ```

To stop paying while it is idle, destroy it. The volume and bucket are protected, and Spaces deletes a bucket only when it is empty, old versions included. First empty the bucket in the control panel (Spaces Object Storage, the bucket in project `rsvp-dev`); what you delete stays as old versions for 30 days, so destroy after that, or delete the old versions sooner with any S3 client and a key for the bucket. Then:

```sh
cd deploy/infra
pulumi state unprotect --all -s dev
pulumi destroy -s dev
```

The stack and its secret remain, so the next push to `dev` rebuilds it with an empty database; bootstrap its admin again.

## Cost (USD per month, approximate)

| Item                                                  | Cost |
| ----------------------------------------------------- | ---: |
| Droplet `s-1vcpu-1gb` (includes 1 TB egress)          |    6 |
| Volume, 1 GiB                                         | 0.10 |
| Spaces (250 GiB, 1 TB egress, shared by every bucket) |    5 |
| Cloudflare, Pulumi Cloud, GitHub Actions              |    0 |
| **Total**                                             |  ~11 |
| Dev while it exists: its droplet and volume           | 6.10 |
| **Total with dev**                                    |  ~17 |
