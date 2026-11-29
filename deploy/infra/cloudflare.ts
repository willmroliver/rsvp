import * as cloudflare from "@pulumi/cloudflare";
import * as pulumi from "@pulumi/pulumi";
import { upstream, zone, type Stack } from "./site.ts";

const settings = {
  http3: "on",
  "0rtt": "on",
  early_hints: "on",
  ssl: "strict",
  always_use_https: "on",
  min_tls_version: "1.2",
  tls_1_3: "on",
  speed_brain: "off",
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

export const edge = (stack: Stack, hostname: string): pulumi.Output<string> => {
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
  if (stack === "prod") {
    Object.entries(settings).forEach(([id, value]) => {
      new cloudflare.ZoneSetting(id, { zoneId: site.id, settingId: id, value });
    });
    new cloudflare.UniversalSslSetting("rsvp", {
      zoneId: site.id,
      enabled: true,
    });
    new cloudflare.TieredCache("rsvp", { zoneId: site.id, value: "on" });
  }
  return pulumi.secret(
    cloudflare.getZeroTrustTunnelCloudflaredTokenOutput({
      accountId,
      tunnelId: tunnel.id,
    }).token,
  );
};
