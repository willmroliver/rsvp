# deploy

How the rsvp site runs in production at `https://wedding.willoliver.io`, with a copy for trying changes at `https://wedding-dev.willoliver.io`: a Pulumi program in TypeScript for DigitalOcean and Cloudflare, the production image, and the GitHub Actions pipeline that ships it. Workflows live in `.github/workflows`, where GitHub requires them. Conventions are in `AGENTS.md`.

Status: both stacks are provisioned, and production is live.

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
            Volume at /mnt/data: db.sqlite3  --litestream-->  R2 bucket (Cloudflare, EU)
```

- **Region.** Frankfurt sits between the guests in the UK and in Italy.
- **State.** The SQLite database sits on a block volume, so it survives the droplet being replaced. Litestream wraps the app: it restores the database when the volume is empty and streams every change to the stack's R2 bucket. The droplet's key can write and delete there, so a bucket lock keeps the last week's daily snapshots out of its reach. See [Backups](#backups).
- **Host.** Disposable. Cloud-init installs Docker, mounts the volume and creates a `deploy` user; the next deploy brings the services back. SSH is the only open port, key-only, no root login. Security updates install unattended, and when one needs a reboot, such as a new kernel, the droplet restarts at 04:00 UTC; Docker waits for the volume to be mounted and brings the services back.
- **Containers.** Both services run with a read-only root filesystem, no Linux capabilities and `no-new-privileges`, locally too. The app writes only to the database at `/data` and to a `tmpfs` at `/tmp`, where SQLite keeps its temporary files; `sqlite3` and `rsvp-admin`, run through `docker compose exec`, work within the same limits.
- **Edge.** Cloudflare terminates TLS close to each guest over HTTP/3, sends 103 Early Hints, and serves static assets from its cache according to the app's `Cache-Control` headers. Pages are personal, so HTML is never cached; it travels the tunnel to Frankfurt. The app sets its own `Content-Security-Policy`, `Referrer-Policy` and `Permissions-Policy` on every response, locally too; Cloudflare adds HSTS and `nosniff`.
- **Email.** The app sends through Cloudflare Email Sending's REST API, over HTTPS from the droplet, with a send-only token. Each stack sends from `rsvp@` its own hostname. See [Email](#email).
- **Translation suggestions.** An admin translating a text can ask Cloudflare Workers AI for a suggestion, over its REST API with a token that can only run models. See [Translation suggestions](#translation-suggestions).
- **Certificates.** None to manage. Cloudflare's Universal SSL certificate covers `willoliver.io` and `*.willoliver.io` and is issued and renewed by Cloudflare; `infra/cloudflare.ts` pins it on, with SSL mode Full (strict), HTTPS only, HSTS and TLS 1.2 or later. Between Cloudflare and the droplet, the tunnel is encrypted by `cloudflared` itself, so the origin holds no certificate and opens no web port.

## Secrets

- **Provider tokens** (DigitalOcean, Cloudflare, Pulumi): GitHub environments and your shell. Never in the repo.
- **The app's `SECRET`**: a Pulumi config secret. It signs every sign-in link, including the ones printed as QR codes, so it must never change. Keep a copy in a password manager.
- **`emailToken` and `replyTo`**: Pulumi config secrets for each stack. `emailToken` is a Cloudflare token that can only send email, separate from the deploy token; `replyTo` is the address guests' replies go to, kept secret because the repository is public. See [Email](#email).
- **`aiToken`**: a Pulumi config secret for each stack, a Cloudflare token that can only run Workers AI models, separate from the other two. See [Translation suggestions](#translation-suggestions).
- **`backupKeyId` and `backupKey`**: Pulumi config secrets for each stack, an R2 token that can read, write and list objects in that stack's bucket alone. You make it by hand once the bucket exists, so the deploy token needs no right to create tokens. See [Keys](#keys).
- **Everything else**: created by Pulumi and read by CI from stack outputs. This covers the deploy SSH key, the droplet's SSH host key (so CI pins it instead of trusting on first use) and the tunnel token.

## Layout

```
deploy/
  Dockerfile         deps, build (with format check and tests) and runtime stages; context is the repo root
  node               runs node or npm in a container: deploy/node npm run check
  infra/
    site.ts          the site in its own terms: stacks, Target and files; no Pulumi imports
    digitalocean.ts  droplet, volume, firewall, SSH keys, project
    cloudflare.ts    zone settings, certificates, tiered cache, tunnel, DNS, email sending, rate limit, backup bucket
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
make local-admin ARGS="first_name=Will last_name=Oliver email= mobile="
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
   - Cloudflare: for `production`, a token limited to the `willoliver.io` zone with Zone Read, DNS Edit, Zone Settings Edit, Cache Settings Edit, SSL and Certificates Edit, Email Sending Edit and Zone WAF Edit (for the rate limiting rule), plus Account Cloudflare Tunnel Edit and Account Workers R2 Storage Edit. For `preview`, the same permissions at Read. If a run reports a missing permission, add the one it names.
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
   cd rsvp && docker compose -f compose.json exec app rsvp-admin first_name=Will last_name=Oliver email= mobile=
   ```

   `rsvp-admin` takes the fields of the new-household form (every field must be present; leave optional ones empty) and prints your sign-in link. It refuses once an admin exists; run it with no arguments at any time to print the admins' links. Add the rest of your household from the admin pages.

## Email

The app sends three kinds of email, each in the guest's own language: a guest's sign-in link (an admin's **Email everyone their link** on a household's page, or the guest asking for it on the signed-out page), and a copy of an RSVP, with the guest's events attached as a calendar file. `Platform.Cloudflare.Email` posts each message to Cloudflare's `/accounts/{account}/email/sending/send`; without a token, `Platform.Mail.log` writes the message to the log instead, which is how it runs locally.

- **Environment.** `site.ts` gives the app `CLOUDFLARE_ACCOUNT` (the account that owns the zone, read by `cloudflare.ts`, which translation suggestions use too), `MAIL_TOKEN` (`emailToken`), `MAIL_FROM` (`Ari & Will <rsvp@wedding.willoliver.io>` on `prod`, likewise on `dev`) and `MAIL_REPLY_TO` (`replyTo`). The local target sets none of them, so it logs. The app logs neither the token nor, when it has one, any message's content, since messages carry sign-in links.
- **Sending domains.** `cloudflare.ts` onboards each stack's hostname as an Email Sending subdomain. Email Service then adds the records it needs and keeps them locked: MX, SPF and DKIM on `cf-bounce.` the hostname, and DMARC on `_dmarc.` the hostname when none exists. These sit on names below the hostname, so they don't clash with the hostname's proxied CNAME to the tunnel. They are not declared here: the provider exposes neither the DKIM key nor the records.
- **Rate limit.** Asking for a link by email always answers the same, so it can't reveal who is on the list, but each request may send mail. The zone's one free rate limiting rule, declared by `prod` with the other zone-wide settings, blocks an IP for 10 seconds once it makes more than 3 requests to `/auth/email` in 10 seconds, on both hostnames, since the free plan matches on the path alone. `authEmail` in `site.ts` is the app's `Path.auth_email`; the app's tests pin that path, so a change to it fails there first. The limit is per IP, so it slows one sender rather than capping the total; past the 3,000 emails a month that Workers Paid includes, sending costs $0.35 per 1,000, and Cloudflare's daily quota for the account is the hard ceiling.
- **No incoming mail.** Mail sent to `rsvp@` a hostname is not received: Email Routing would need MX and SPF records on the hostname itself, and Cloudflare serves no other records beside a proxied CNAME. Guests' replies reach you through `Reply-To`.

### Setting up email

1. **Workers Paid.** On the Workers Free plan, Email Sending sends only to verified destination addresses. Subscribe the account to Workers Paid in the Cloudflare dashboard (**Workers & Pages**, then **Plans**).
2. **Send-only token.** In **My Profile** > **API Tokens**, create a custom token with Account > **Email Sending** > Edit, for this account only, and nothing else. It is what the app holds, so it can do nothing but send.
3. **Secrets for both stacks.** From `deploy/infra`:

   ```sh
   for stack in prod dev; do
     pulumi config set --secret -s "$stack" emailToken
     pulumi config set --secret -s "$stack" replyTo
   done
   ```

   Paste the send-only token at the first prompt and the address replies should reach at the second; given no value, `pulumi config set` prompts for it, so neither lands in your shell history. Commit `Pulumi.prod.yaml` and `Pulumi.dev.yaml`; the values in them are encrypted. Every deploy fails until both are set, since the program requires them.
4. **Deploy token.** Add Zone > **Email Sending** > Edit and Zone > **Zone WAF** > Edit to the `production` Cloudflare token, and the same at Read to the `preview` token (step 1 of [One-time setup](#one-time-setup) lists the rest). The `production` token never sends mail.
5. **After the first deploy of each stack.** In **Compute** > **Email Service** > **Email Sending**, check that the hostname is listed and its **Settings** show the DNS records as Locked or Unlocked; both mean they are in place. If they are missing, the API lists what the subdomain expects, to add in **DNS** > **Records**:

   ```sh
   zone=$(curl -s -H "Authorization: Bearer $CLOUDFLARE_API_TOKEN" \
     "https://api.cloudflare.com/client/v4/zones?name=willoliver.io" | jq -r '.result[0].id')
   curl -s -H "Authorization: Bearer $CLOUDFLARE_API_TOKEN" \
     "https://api.cloudflare.com/client/v4/zones/$zone/email/sending/subdomains" | jq '.result[] | {name, tag}'
   curl -s -H "Authorization: Bearer $CLOUDFLARE_API_TOKEN" \
     "https://api.cloudflare.com/client/v4/zones/$zone/email/sending/subdomains/<tag>/dns" | jq .result
   ```

   If the zone already has a rate limiting rule made in the dashboard, the first `prod` deploy cannot create its own; delete that rule first, as the free plan allows one.

### Reading emails locally

Without `MAIL_TOKEN`, every message is written to the app's log: its recipient, subject, plain text, HTML and attachments. Under `make dev` it appears in that terminal; under `make local`, run `docker compose -f deploy/local/compose.json logs app`.

## Translation suggestions

On a text's page under **Translations**, **Suggest a translation** asks Workers AI to translate the source into each language that is missing or out of date. The page comes back with the suggestions in its fields, labelled as suggestions, and nothing is saved until you check them and save. If Workers AI can't be reached or refuses, the page says so and the fields stay as they were. The button appears only when the app has a token and the text needs translating.

- **Environment.** `site.ts` gives the app `AI_TOKEN` (`aiToken`) and `CLOUDFLARE_ACCOUNT`, the account that also sends email. `Platform.Cloudflare.Ai` posts to `/accounts/{account}/ai/run/{model}`. The local target sets no token, so it offers no suggestions.
- **Model.** `@cf/meta/llama-3.3-70b-instruct-fp8-fast`, named once as `Core.Suggestion.model`. It follows instructions, which the dedicated translation model `@cf/meta/m2m100-1.2b` cannot: they carry the site's tone, say what kind of text it is and who reads it (an event's title and description speak to the household invited, so Italian uses _voi_; a form's title, a question and its answers speak to one guest, so _tu_), and ask it to keep names, times and punctuation and reply with the translation alone. Another model that answers in the same shape (`result.response`), such as `@cf/mistralai/mistral-small-3.1-24b-instruct`, is a one-line change.
- **Cost.** Workers AI gives every account 10,000 neurons a day; beyond that, Workers Paid bills $0.011 per 1,000. A suggestion for a title or an answer costs about 7 neurons, a paragraph of description about 30, so the free allowance covers hundreds of suggestions a day, and only admins can ask for one.

### Setting up suggestions

1. **Run-only token.** In **My Profile** > **API Tokens**, create a custom token with Account > **Workers AI** > Read, for this account only, and nothing else. The API reference for running a model accepts Workers AI Read. Cloudflare's getting-started guide also adds Edit; if a suggestion fails with `Authentication error` in the app's log, add it.
2. **Secrets for both stacks.** From `deploy/infra`:

   ```sh
   for stack in prod dev; do
     pulumi config set --secret -s "$stack" aiToken
   done
   ```

   Paste the token at each prompt. Commit `Pulumi.prod.yaml` and `Pulumi.dev.yaml`; the values in them are encrypted. A stack fails to deploy until it has one, since the program requires it.
3. **Deploy token.** Nothing to add: the program declares no Workers AI resource.

## Photos

Guests and admins upload photos into albums. The app checks each file is a JPEG, PNG, WebP, HEIC or AVIF, reads its size and when it was taken with `exiftool`, removes its location, and stores it once, named by the SHA-256 of what was uploaded, in the stack's photos bucket, `rsvp-<stack>-photos`. Cloudflare resizes it on the way out: pages ask for `/cdn-cgi/image/<options>/originals/<file>`, Cloudflare fetches the original from the app once, makes the size asked for and caches it.

- **Environment.** `site.ts` gives the app `R2_ENDPOINT` (the backup bucket's endpoint), `R2_BUCKET`, `R2_ACCESS_KEY_ID` and `R2_SECRET_ACCESS_KEY` (`photosKeyId`, `photosKey`), `IMAGES=transformed`, and `CLOUDFLARE_ZONE` and `CACHE_TOKEN` (`cacheToken`) for clearing a deleted photo from Cloudflare's cache. The local target sets none of them: it keeps photos in `/data/files` and serves originals unresized, so HEIC shows only in Safari there.
- **Zone.** The program turns on `image_resizing` for the zone, in `prod` only, since it is zone-wide; it serves both stacks, and only for originals on the zone itself.
- **Privacy.** Photo URLs carry the file's digest, so they can't be guessed, but anyone given one can open it, as with a shared album link: Cloudflare caches by URL. Pages that list photos are for signed-in guests only.
- **Cost.** Storage is R2's (see (3) below). Transformations are free for 5,000 new sizes a month across the account: one photo at one size counts once a month, whatever the format or however often it is seen. On the Free plan, past 5,000 Cloudflare stops making new sizes for the rest of the month (error 9422) and bills nothing; sizes already made keep being served. A busy wedding month could pass it (3,000 photos in five sizes is 15,000), so buy **Images Paid** ($0.50 per 1,000 beyond) shortly before the day, set a billing notification, and cancel it afterwards if you like.

### Setting up photos

The bucket key can only be scoped to a bucket that exists, and the program needs the key before it creates anything, so the key goes in twice.

1. **Cache token.** In **My Profile** > **API Tokens**, a custom token with Zone > **Cache Purge** > Purge, for the `willoliver.io` zone only. From `deploy/infra`:

   ```sh
   for stack in prod dev; do
     pulumi config set --secret -s "$stack" cacheToken
     pulumi config set --secret -s "$stack" photosKeyId pending
     pulumi config set --secret -s "$stack" photosKey pending
   done
   ```

2. **Deploy.** Commit `Pulumi.prod.yaml` and `Pulumi.dev.yaml` and push. The program creates `rsvp-<stack>-photos` and turns on transformations; uploads fail until the next step, since the key is a placeholder.
3. **Bucket key.** As in [Keys](#keys): an R2 **Account API token** with **Object Read & Write**, applied to `rsvp-<stack>-photos` only, no expiry. Then `pulumi config set --secret -s <stack> photosKeyId` and `photosKey` with its values, commit and push again.
4. **Deploy token.** Nothing to add if it already has Zone Settings Edit and Workers R2 Storage Edit.

## Admin passkeys

On both sites, admin pages need a passkey as well as the sign-in link: an admin registers one on their first visit and verifies with it after that. If an admin loses theirs, another admin resets it with **Reset passkeys** on that admin's card, and their next visit registers a new one. If no admin can get in, open the Droplet Console as in step 4 and delete that admin's passkeys. `sqlite3` runs inside the app's container, as the user that owns the database:

```sh
cd /home/deploy/rsvp && docker compose -f compose.json exec app sqlite3 /data/db.sqlite3 \
  "delete from passkey where user_id = (select id from user where first_name = 'Will' and last_name = 'Oliver')"
```

## Backups

Litestream streams the database to the stack's R2 bucket, `rsvp-<stack>-backup`, under `db/`: each change within a second, compacted into larger files every 30 seconds, 5 minutes and hour, and a snapshot of the whole database each day it changes. Its configuration, `litestream.yml`, comes from `files` in `infra/site.ts`.

- **Location.** The bucket is in R2's EU jurisdiction, so its data stays in the EU, like the droplet's. Its S3 endpoint is `https://<account>.eu.r2.cloudflarestorage.com`, with region `auto`.
- **Key.** The host's key is an R2 token with Object Read & Write on its own bucket alone: it can read, write, list and delete objects there, but can neither change the bucket's settings nor reach another bucket.
- **Lock.** A bucket lock rule refuses deletes and overwrites under `db/0009/`, where Litestream keeps its snapshots, until they are 7 days old. A host whose key is stolen can delete the recent changes but not the last week's snapshots, which leaves at least six days to notice and restore one from before. Only a token that can edit the bucket's settings, such as the deploy token, can remove the rule. Litestream takes a snapshot only on a day the database changed, so after a week without changes even the newest one is past its lock; the volume still holds the database.
- **Retention.** Litestream deletes a snapshot once it is 8 days old, a day after its lock ends, so it never asks R2 for a delete the lock refuses; it keeps every change since the oldest snapshot it still has. `snapshots` in `infra/site.ts` sets the lock, and the retention follows from it. A refused delete would not stop replication: Litestream would log `retention enforcement failed` and try again the next day. `db/0009/` is where Litestream's S3 client puts snapshots (level 9, as four hex digits); after a Litestream upgrade, check they still land there.
- **Cost.** Litestream looks for small files to delete every 5 minutes instead of every 15 seconds, listing two prefixes each time, so both stacks together use about 35,000 of R2's free million Class A operations a month when idle, plus one for each file uploaded. Eight daily snapshots of a database of a few megabytes stay far inside the free 10 GB.

### Keys

Each stack's host needs a key for its bucket, which must exist first. In the Cloudflare dashboard, open **R2 Object Storage**, then **Manage API tokens**, and create an **Account API token** with **Object Read & Write**, applied to that stack's bucket only, with no expiry. Keep the page open, and from `deploy/infra`:

```sh
pulumi config set --secret -s prod backupKeyId
pulumi config set --secret -s prod backupKey
```

Paste the token's **Access Key ID** at the first prompt and its **Secret Access Key** at the second, then commit `Pulumi.prod.yaml`; likewise with `-s dev` and a token for `rsvp-dev-backup`. Every deploy fails until both are set. A new stack must create its bucket before its key can exist: set both to a placeholder and deploy, which creates the bucket but fails its health check, since the app cannot restore with a placeholder key; then make the key and deploy again.

### Checking a restore

From the Droplet Console as `deploy`, or `ssh rsvp`:

```sh
cd rsvp
docker compose -f compose.json logs app | grep -i -E 'error|warn'
docker compose -f compose.json exec app litestream ltx -config /etc/litestream.yml -level 9 /data/db.sqlite3
docker compose -f compose.json exec app sh -c '
  litestream restore -config /etc/litestream.yml -o /tmp/check.sqlite3 -integrity-check full /data/db.sqlite3 &&
  sqlite3 /tmp/check.sqlite3 "select count(*) from user" &&
  sqlite3 /data/db.sqlite3 "select count(*) from user"
  rm -f /tmp/check.sqlite3*'
```

The first command prints nothing. The second lists the snapshots, at least one. The third restores the bucket's copy into the container's `/tmp`, checks its integrity and prints the same count twice. A wrong key does not stop the site, only replication, so check a restore whenever the key changes.

### After a compromise

Revoke the stack's token in the dashboard, so the host can no longer touch the bucket, and replace the droplet. Then make a new key, deploy, and restore a snapshot from before the compromise; `litestream ltx -level 9`, as above, lists them with their times:

```sh
cd rsvp
docker compose -f compose.json stop app
docker compose -f compose.json run --rm app sh -c '
  rm -rf /data/db.sqlite3* /data/.*-litestream &&
  litestream restore -config /etc/litestream.yml -timestamp 2026-12-24T00:00:00Z /data/db.sqlite3'
docker compose -f compose.json up --detach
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
   cd rsvp && docker compose -f compose.json exec app rsvp-admin first_name=Will last_name=Oliver email= mobile=
   ```

To stop paying while it is idle, destroy everything but its data:

```sh
cd deploy/infra
pulumi destroy -s dev --exclude-protected
```

The volume ($0.10 a month) and the bucket (free) are protected, so they stay, and the next push to `dev` brings it back with its database and the same key. To delete them too, first remove the bucket's lock rule in the Cloudflare dashboard (**R2 Object Storage**, the bucket, **Settings**) and empty the bucket, then run `pulumi state unprotect --all -s dev` and `pulumi destroy -s dev`. The stack and its secrets remain, so the next push rebuilds it with an empty database and a new bucket; if that deploy fails its health check, the old key does not reach the new bucket, so make a new one as in [Keys](#keys) and push again. Then bootstrap its admin again.

## Cost (USD per month, approximate)

| Item                                                                | Cost |
| ------------------------------------------------------------------- | ---: |
| Droplet `s-1vcpu-1gb` (includes 1 TB egress)                        |    6 |
| Volume, 1 GiB                                                       | 0.10 |
| Cloudflare Workers Paid, for Email Sending (1)                      |    5 |
| Workers AI, within 10,000 free neurons a day (2)                    |    0 |
| Cloudflare otherwise, R2 included (3), Pulumi Cloud, GitHub Actions |    0 |
| Image transformations, within 5,000 free a month (4)                |    0 |
| **Total**                                                           |  ~11 |
| Dev while it exists: its droplet and volume                         | 6.10 |
| **Total with dev**                                                  |  ~17 |

(1) It includes 3,000 emails a month across the account, then bills $0.35 per 1,000.

(2) Beyond that, $0.011 per 1,000 neurons; see [Translation suggestions](#translation-suggestions).

(3) R2's free tier, for the whole account, covers 10 GB-month of storage, 1 million Class A operations (writes and lists) and 10 million Class B operations (reads) a month. Past it, R2 bills $0.015 per GB-month and $4.50 per million Class A operations. Both stacks' backups use a small part of it; see [Backups](#backups). A wedding's photos, around 3,000 at 3–5 MB, take most of the free storage, so expect well under $1 a month beyond it.

(4) With Images Paid, $0.50 per 1,000 new sizes past 5,000 a month; see [Photos](#photos).
