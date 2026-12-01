import * as digitalocean from "@pulumi/digitalocean";
import * as pulumi from "@pulumi/pulumi";
import * as tls from "@pulumi/tls";
import { admins, uid, volume, type Stack } from "./site.ts";

const region = digitalocean.Region.FRA1;
const user = "deploy";
const dir = `/home/${user}/rsvp`;
const anywhere = ["0.0.0.0/0", "::/0"];

const keypair = (name: string): tls.PrivateKey =>
  new tls.PrivateKey(name, { algorithm: "ED25519" });

const init = (keys: {
  readonly deploy: string;
  readonly hostPrivate: string;
  readonly hostPublic: string;
  readonly consolePrivate: string;
  readonly consolePublic: string;
  readonly disk: string;
}): string =>
  `#cloud-config\n${JSON.stringify({
    groups: ["docker"],
    users: [
      {
        name: user,
        groups: ["docker"],
        shell: "/bin/bash",
        lock_passwd: true,
        ssh_authorized_keys: [keys.deploy, ...admins],
      },
    ],
    timezone: "Etc/UTC",
    disable_root: true,
    ssh_pwauth: false,
    ssh_deletekeys: true,
    ssh_keys: {
      ed25519_private: keys.hostPrivate,
      ed25519_public: keys.hostPublic,
      ecdsa_private: keys.consolePrivate,
      ecdsa_public: keys.consolePublic,
    },
    write_files: [
      {
        path: "/etc/docker/daemon.json",
        content: JSON.stringify({ "log-driver": "local" }),
      },
      {
        path: "/etc/systemd/system/docker.service.d/volume.conf",
        content: `[Unit]\nRequiresMountsFor=${volume}\n`,
      },
      {
        path: "/etc/apt/apt.conf.d/52unattended-upgrades-local",
        content: [
          'APT::Periodic::Update-Package-Lists "1";',
          'APT::Periodic::Unattended-Upgrade "1";',
          "#clear Unattended-Upgrade::Allowed-Origins;",
          'Unattended-Upgrade::Allowed-Origins { "${distro_id}:${distro_codename}"; "${distro_id}:${distro_codename}-security"; };',
          'Unattended-Upgrade::Automatic-Reboot "true";',
          'Unattended-Upgrade::Automatic-Reboot-Time "04:00";',
        ]
          .map((line) => `${line}\n`)
          .join(""),
      },
    ],
    package_update: true,
    packages: ["docker.io", "docker-compose-v2", "unattended-upgrades"],
    mounts: [
      [
        `/dev/disk/by-id/scsi-0DO_Volume_${keys.disk}`,
        volume,
        "ext4",
        "defaults,nofail,discard",
        "0",
        "2",
      ],
    ],
    runcmd: [
      ["chown", `${String(uid)}:${String(uid)}`, volume],
      ["install", "-d", "-o", user, "-g", user, dir],
    ],
  })}\n`;

export const host = () => {
  const deploy = keypair("deploy");
  const identity = keypair("host");
  const webConsole = new tls.PrivateKey("console", {
    algorithm: "ECDSA",
    ecdsaCurve: "P256",
  });
  const disk = new digitalocean.Volume(
    "data",
    {
      region,
      size: 1,
      initialFilesystemType: digitalocean.FileSystemType.EXT4,
    },
    { protect: true },
  );
  const droplet = new digitalocean.Droplet(
    "host",
    {
      image: "ubuntu-24-04-x64",
      region,
      size: digitalocean.DropletSlug.DropletS1VCPU1GB,
      ipv6: true,
      monitoring: true,
      volumeIds: [disk.id],
      userData: pulumi
        .output({
          deploy: deploy.publicKeyOpenssh,
          hostPrivate: identity.privateKeyOpenssh,
          hostPublic: identity.publicKeyOpenssh,
          consolePrivate: webConsole.privateKeyOpenssh,
          consolePublic: webConsole.publicKeyOpenssh,
          disk: disk.name,
        })
        .apply(init),
    },
    { deleteBeforeReplace: true },
  );
  new digitalocean.Firewall("ssh", {
    dropletIds: [droplet.id.apply(Number)],
    inboundRules: [
      { protocol: "tcp", portRange: "22", sourceAddresses: anywhere },
    ],
    outboundRules: [
      ...["tcp", "udp"].map((protocol) => ({
        protocol,
        portRange: "1-65535",
        destinationAddresses: anywhere,
      })),
      { protocol: "icmp", destinationAddresses: anywhere },
    ],
  });
  return {
    ip: droplet.ipv4Address,
    user,
    dir,
    key: deploy.privateKeyOpenssh,
    known: pulumi.interpolate`${droplet.ipv4Address} ${identity.publicKeyOpenssh.apply((key) => key.trim())}`,
    urns: [droplet.dropletUrn, disk.volumeUrn],
  };
};

export const project = (
  stack: Stack,
  resources: readonly pulumi.Input<string>[],
) =>
  new digitalocean.Project("rsvp", {
    name: `rsvp-${stack}`,
    purpose: "Web Application",
    environment: "Production",
    resources: [...resources],
  });
