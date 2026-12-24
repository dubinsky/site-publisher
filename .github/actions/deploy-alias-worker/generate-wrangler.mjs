#!/usr/bin/env node
import { readFileSync, writeFileSync } from "node:fs";
import { pathToFileURL } from "node:url";

export function tomlString(value) {
  return `"${String(value)
    .replace(/\\/g, "\\\\")
    .replace(/"/g, '\\"')
    .replace(/\n/g, "\\n")
    .replace(/\r/g, "\\r")
    .replace(/\t/g, "\\t")}"`;
}

export function routePatterns(hostname, aliases) {
  const patterns = new Set();
  for (const entry of aliases ?? []) {
    const prefix = (entry.from ?? []).join("/");
    if (!prefix) continue;
    patterns.add(`${hostname}/${prefix}`);
    patterns.add(`${hostname}/${prefix}/`);
    patterns.add(`${hostname}/${prefix}/*`);
  }
  return [...patterns].sort();
}

export function wranglerToml({
  aliases,
  hostname,
  zoneName,
  workerName,
  accountId,
}) {
  const patterns = routePatterns(hostname, aliases);
  const routes = patterns.map((pattern) =>
    `[[routes]]\npattern = ${tomlString(pattern)}\nzone_name = ${tomlString(zoneName)}`
  ).join("\n\n");

  const toml = `name = ${tomlString(workerName)}
main = "worker.js"
compatibility_date = "2026-08-28"
account_id = ${tomlString(accountId)}
workers_dev = false

${routes}
`;
  return { toml, patterns };
}

function main(argv) {
  const jsonPath = argv[2];
  const hostname = argv[3];
  const zoneName = argv[4];
  const workerName = argv[5];
  const accountId = argv[6];
  const outPath = argv[7];

  const data = JSON.parse(readFileSync(jsonPath, "utf8"));
  const { toml, patterns } = wranglerToml({
    aliases: data.aliases ?? [],
    hostname,
    zoneName,
    workerName,
    accountId,
  });
  writeFileSync(outPath, toml);
  console.log(`wrote ${patterns.length} Worker routes to ${outPath}`);
}

const invoked = process.argv[1] && pathToFileURL(process.argv[1]).href === import.meta.url;
if (invoked) main(process.argv);
