#!/usr/bin/env node
import { mkdtempSync, readFileSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { spawnSync } from "node:child_process";
import { fileURLToPath } from "node:url";
import { routePatterns, tomlString, wranglerToml } from "./generate-wrangler.mjs";

function assert(condition, message) {
  if (!condition) throw new Error(message);
}

const hostname = "www.example.test";
const aliases = [
  { from: ["rgada"] },
  { from: ["archive", "rgada"] },
  { from: ['quote"prefix'] },
];

const patterns = routePatterns(hostname, aliases);
assert(patterns.includes("www.example.test/rgada"), patterns.join("\n"));
assert(patterns.includes("www.example.test/rgada/"), patterns.join("\n"));
assert(patterns.includes("www.example.test/rgada/*"), patterns.join("\n"));
assert(!patterns.includes("www.example.test/rgada*"), patterns.join("\n"));
assert(patterns.includes("www.example.test/archive/rgada/*"), patterns.join("\n"));
assert(!patterns.some((pattern) => pattern.includes("rgada-notes")), patterns.join("\n"));

assert(tomlString('a"b\\c') === '"a\\"b\\\\c"', tomlString('a"b\\c'));

const { toml } = wranglerToml({
  aliases,
  hostname,
  zoneName: 'zone"name',
  workerName: "worker",
  accountId: "abc",
});
assert(toml.includes('pattern = "www.example.test/rgada"'), toml);
assert(toml.includes('pattern = "www.example.test/rgada/*"'), toml);
assert(!toml.includes('pattern = "www.example.test/rgada*"'), toml);
assert(toml.includes('zone_name = "zone\\"name"'), toml);
assert(toml.includes('pattern = "www.example.test/quote\\"prefix"'), toml);

const dir = mkdtempSync(join(tmpdir(), "generate-wrangler-"));
const jsonPath = join(dir, "collection-aliases.json");
const outPath = join(dir, "wrangler.toml");
writeFileSync(jsonPath, JSON.stringify({ aliases: [{ from: ["rgada"] }] }));
const script = fileURLToPath(new URL("./generate-wrangler.mjs", import.meta.url));
const ran = spawnSync(process.execPath, [
  script,
  jsonPath,
  hostname,
  "example.test",
  "alias-worker",
  "account",
  outPath,
], { encoding: "utf8" });
assert(ran.status === 0, ran.stderr || ran.stdout);
const written = readFileSync(outPath, "utf8");
assert(written.includes('pattern = "www.example.test/rgada/"'), written);
assert(ran.stdout.includes("wrote 3 Worker routes"), ran.stdout);

console.log("generate-wrangler tests passed");
