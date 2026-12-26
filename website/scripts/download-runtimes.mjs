// Downloads the WASI runtimes of `runtimes.json` from the release of their repository into `static/runtimes`, which the
// Playground runs the runtime attacks on.
// A file that is already there with its checksum is kept.
import { createHash } from "node:crypto";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const root = join(dirname(fileURLToPath(import.meta.url)), "..");
const { repository, tag, files } = JSON.parse(
  readFileSync(join(root, "runtimes.json"), "utf8"),
);
const directory = join(root, "static", "runtimes");

const sha256Of = (bytes) => createHash("sha256").update(bytes).digest("hex");

const hasFile = (path, sha256) => {
  try {
    return sha256Of(readFileSync(path)) === sha256;
  } catch {
    return false;
  }
};

mkdirSync(directory, { recursive: true });
for (const [name, { sha256 }] of Object.entries(files)) {
  const path = join(directory, name);
  if (hasFile(path, sha256)) continue;
  const url = `https://github.com/${repository}/releases/download/${tag}/${name}`;
  const response = await fetch(url);
  if (!response.ok) {
    throw new Error(
      `cannot download ${url}: ${response.status} ${response.statusText}`,
    );
  }
  const bytes = new Uint8Array(await response.arrayBuffer());
  if (sha256Of(bytes) !== sha256) {
    throw new Error(`${url} does not have the checksum ${sha256}`);
  }
  writeFileSync(path, bytes);
  console.log(`downloaded ${name}`);
}
