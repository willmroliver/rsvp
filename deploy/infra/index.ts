import * as pulumi from "@pulumi/pulumi";
import { edge, store } from "./cloudflare.ts";
import { host, project } from "./digitalocean.ts";
import * as site from "./site.ts";

const isStack = (name: string): name is site.Stack =>
  Object.hasOwn(site.hostnames, name);

const stack = pulumi.getStack();
if (!isStack(stack)) {
  throw new Error(`stack ${stack} has no hostname in site.ts`);
}
const hostname = site.hostnames[stack];
const config = new pulumi.Config();
const secret = config.requireSecret("secret");
const proxy = edge(stack, hostname);
const server = host();
const backup = store(stack, proxy.account);
project(stack, server.urns);

export const url = `https://${hostname}`;

export const ssh = {
  host: server.ip,
  user: server.user,
  dir: server.dir,
  key: server.key,
  known: server.known,
};

export const files = pulumi
  .output({
    hostname,
    secret,
    tunnel: proxy.tunnel,
    account: proxy.account,
    mail: {
      token: config.requireSecret("emailToken"),
      replyTo: config.requireSecret("replyTo"),
    },
    ai: config.requireSecret("aiToken"),
    bucket: {
      endpoint: backup.endpoint,
      region: backup.region,
      name: backup.name,
      id: config.requireSecret("backupKeyId"),
      key: config.requireSecret("backupKey"),
    },
    photos: {
      name: backup.photos,
      id: config.requireSecret("photosKeyId"),
      key: config.requireSecret("photosKey"),
    },
    cache: {
      zone: proxy.zone,
      token: config.requireSecret("cacheToken"),
    },
  })
  .apply((values) => site.files({ kind: "cloud", ...values }));
