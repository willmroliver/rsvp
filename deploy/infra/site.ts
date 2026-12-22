export const zone = "willoliver.io";
export const hostnames = {
  prod: `wedding.${zone}`,
  dev: `wedding-dev.${zone}`,
};
export const port = 8080;
export const uid = 10001;
export const volume = "/mnt/data";
export const admins: readonly string[] = [];
export const local = { data: "data", backup: "backup" };
export const authEmail = "/auth/email";

const day = 24 * 60 * 60;
const prefix = "db";
export const snapshots = { prefix: `${prefix}/0009/`, lock: 7 * day };

export type Stack = keyof typeof hostnames;

export type Target =
  | { readonly kind: "local" }
  | {
      readonly kind: "cloud";
      readonly hostname: string;
      readonly secret: string;
      readonly tunnel: string;
      readonly account: string;
      readonly mail: {
        readonly token: string;
        readonly replyTo: string;
      };
      readonly ai: string;
      readonly bucket: {
        readonly endpoint: string;
        readonly region: string;
        readonly name: string;
        readonly id: string;
        readonly key: string;
      };
      readonly photos: {
        readonly name: string;
        readonly id: string;
        readonly key: string;
      };
      readonly cache: {
        readonly zone: string;
        readonly token: string;
      };
    };

const app = "app";
const tunnel = "tunnel";
const data = "/data";
const backup = "/backup";
const tmp = "/tmp";
const database = `${data}/db.sqlite3`;
const litestream = "litestream.yml";
const config = `/etc/${litestream}`;
const maps = "AIzaSyDarOOUTBkCbJuTTEi3xSI83_bQLlPh7-k";
const sender = "Will & Ari";

export const upstream = `http://${app}:${String(port)}`;

const env = (service: string): string => `${service}.env`;

const json = (value: unknown): string => `${JSON.stringify(value, null, 2)}\n`;

const dotenv = (vars: Readonly<Record<string, string>>): string =>
  Object.entries(vars)
    .map(([name, value]) => `${name}=${value}\n`)
    .join("");

const hardened = {
  read_only: true,
  cap_drop: ["ALL"],
  security_opt: ["no-new-privileges:true"],
};

const run = [
  "sh",
  "-c",
  [
    `litestream restore -config ${config} -if-db-not-exists -if-replica-exists ${database}`,
    `exec litestream replicate -config ${config} -exec rsvp`,
  ].join(" && "),
];

const replica = (target: Target) =>
  target.kind === "local"
    ? { type: "file", path: backup }
    : {
        type: "s3",
        bucket: target.bucket.name,
        path: prefix,
        endpoint: target.bucket.endpoint,
        region: target.bucket.region,
      };

const state = (target: Target): string =>
  `${data}/.${target.kind === "local" ? local.backup : target.bucket.name}-litestream`;

const vars = (target: Target): Readonly<Record<string, string>> => ({
  PORT: String(port),
  DB: `sqlite3:${database}?busy_timeout=5000`,
  MAPS_KEY: maps,
  ...(target.kind === "local"
    ? {
        ORIGIN: `http://localhost:${String(port)}`,
        SECRET: "local secret, not for production",
      }
    : {
        ORIGIN: `https://${target.hostname}`,
        SECRET: target.secret,
        LITESTREAM_ACCESS_KEY_ID: target.bucket.id,
        LITESTREAM_SECRET_ACCESS_KEY: target.bucket.key,
        CLOUDFLARE_ACCOUNT: target.account,
        MAIL_TOKEN: target.mail.token,
        MAIL_FROM: `${sender} <rsvp@${target.hostname}>`,
        MAIL_REPLY_TO: target.mail.replyTo,
        AI_TOKEN: target.ai,
        R2_ENDPOINT: target.bucket.endpoint,
        R2_BUCKET: target.photos.name,
        R2_ACCESS_KEY_ID: target.photos.id,
        R2_SECRET_ACCESS_KEY: target.photos.key,
        IMAGES: "transformed",
        CLOUDFLARE_ZONE: target.cache.zone,
        CACHE_TOKEN: target.cache.token,
      }),
});

const services = (target: Target) =>
  target.kind === "local"
    ? {
        [app]: {
          image: "rsvp:local",
          build: { context: "../..", dockerfile: "deploy/Dockerfile" },
          ports: [`${String(port)}:${String(port)}`],
          env_file: [env(app)],
          volumes: [
            `./${local.data}:${data}`,
            `./${local.backup}:${backup}`,
            `./${litestream}:${config}:ro`,
          ],
          tmpfs: [tmp],
          command: run,
          ...hardened,
        },
      }
    : {
        [app]: {
          image: "rsvp:${TAG:?}",
          restart: "unless-stopped",
          env_file: [env(app)],
          volumes: [`${volume}:${data}`, `./${litestream}:${config}:ro`],
          tmpfs: [tmp],
          command: run,
          ...hardened,
        },
        [tunnel]: {
          image: "cloudflare/cloudflared:2026.11.2",
          restart: "unless-stopped",
          command: ["tunnel", "--no-autoupdate", "run"],
          env_file: [env(tunnel)],
          depends_on: [app],
          ...hardened,
        },
      };

export const files = (target: Target): Readonly<Record<string, string>> => ({
  "compose.json": json({
    name: `rsvp-${target.kind}`,
    services: services(target),
  }),
  [litestream]: json({
    snapshot: {
      interval: `${String(day)}s`,
      retention: `${String(snapshots.lock + day)}s`,
    },
    "l0-retention-check-interval": "5m",
    dbs: [
      { path: database, "meta-path": state(target), replica: replica(target) },
    ],
  }),
  [env(app)]: dotenv(vars(target)),
  ...(target.kind === "cloud"
    ? { [env(tunnel)]: dotenv({ TUNNEL_TOKEN: target.tunnel }) }
    : {}),
});
