import * as cloudflare from "@pulumi/cloudflare";
import * as pulumi from "@pulumi/pulumi";
import { authEmail, snapshots, upstream, zone, type Stack } from "./site.ts";

const jurisdiction = "eu";

const settings = {
  http3: "on",
  "0rtt": "on",
  early_hints: "on",
  ssl: "strict",
  always_use_https: "on",
  min_tls_version: "1.2",
  tls_1_3: "on",
  speed_brain: "off",
  image_resizing: "on",
  security_header: {
    strict_transport_security: {
      enabled: true,
      max_age: 31536000,
      include_subdomains: false,
      preload: false,
      nosniff: true,
    },
  },
};

export const edge = (stack: Stack, hostname: string) => {
  const site = cloudflare.getZoneOutput({ filter: { name: zone } });
  const accountId = site.account.id;
  const tunnel = new cloudflare.ZeroTrustTunnelCloudflared("rsvp", {
    accountId,
    name: `rsvp-${stack}`,
    configSrc: "cloudflare",
  });
  new cloudflare.ZeroTrustTunnelCloudflaredConfig("rsvp", {
    accountId,
    tunnelId: tunnel.id,
    config: {
      ingresses: [
        { hostname, service: upstream },
        { service: "http_status:404" },
      ],
    },
  });
  new cloudflare.DnsRecord("rsvp", {
    zoneId: site.id,
    name: hostname,
    type: "CNAME",
    content: pulumi.interpolate`${tunnel.id}.cfargotunnel.com`,
    proxied: true,
    ttl: 1,
  });
  new cloudflare.EmailSendingSubdomain("rsvp", {
    zoneId: site.id,
    name: hostname,
  });
  if (stack === "prod") {
    Object.entries(settings).forEach(([id, value]) => {
      new cloudflare.ZoneSetting(id, { zoneId: site.id, settingId: id, value });
    });
    new cloudflare.UniversalSslSetting("rsvp", {
      zoneId: site.id,
      enabled: true,
    });
    new cloudflare.TieredCache("rsvp", { zoneId: site.id, value: "on" });
    new cloudflare.Ruleset("rsvp", {
      zoneId: site.id,
      name: "rsvp",
      kind: "zone",
      phase: "http_ratelimit",
      rules: [
        {
          description: "email me my link",
          expression: `(http.request.uri.path eq "${authEmail}")`,
          action: "block",
          ratelimit: {
            characteristics: ["ip.src", "cf.colo.id"],
            period: 10,
            requestsPerPeriod: 3,
            mitigationTimeout: 10,
          },
        },
      ],
    });
  }
  return {
    account: accountId,
    zone: site.id,
    tunnel: pulumi.secret(
      cloudflare.getZeroTrustTunnelCloudflaredTokenOutput({
        accountId,
        tunnelId: tunnel.id,
      }).token,
    ),
  };
};

export const store = (stack: Stack, account: pulumi.Input<string>) => {
  const bucket = new cloudflare.R2Bucket(
    "backup",
    { accountId: account, name: `rsvp-${stack}-backup`, jurisdiction },
    { protect: true },
  );
  new cloudflare.R2BucketLock("backup", {
    accountId: account,
    bucketName: bucket.name,
    jurisdiction,
    rules: [
      {
        id: "snapshots",
        enabled: true,
        prefix: snapshots.prefix,
        condition: { type: "Age", maxAgeSeconds: snapshots.lock },
      },
    ],
  });
  const photos = new cloudflare.R2Bucket(
    "photos",
    { accountId: account, name: `rsvp-${stack}-photos`, jurisdiction },
    { protect: true },
  );
  return {
    endpoint: pulumi.interpolate`https://${account}.${jurisdiction}.r2.cloudflarestorage.com`,
    region: "auto",
    name: bucket.name,
    photos: photos.name,
  };
};
