import { chmodSync, mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { files, local } from "./site.ts";

const root = join(import.meta.dirname, "..", "local");

Object.values(local).forEach((dir) => {
  mkdirSync(join(root, dir), { recursive: true });
  chmodSync(join(root, dir), 0o777);
});

Object.entries(files({ kind: "local" })).forEach(([name, body]) => {
  writeFileSync(join(root, name), body);
});
