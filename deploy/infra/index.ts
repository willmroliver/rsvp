import * as pulumi from "@pulumi/pulumi";
import { edge } from "./cloudflare.ts";
import { host, project, store } from "./digitalocean.ts";
import * as site from "./site.ts";

const secret = new pulumi.Config().requireSecret("secret");
const server = host();
const backup = store();
project([...server.urns, backup.urn]);

export const url = `https://${site.hostname}`;

export const ssh = {
  host: server.ip,
  user: server.user,
  dir: server.dir,
  key: server.key,
  known: server.known,
};

export const files = pulumi
  .output({ secret, tunnel: edge(), bucket: backup.bucket })
  .apply((values) => site.files({ kind: "cloud", ...values }));
