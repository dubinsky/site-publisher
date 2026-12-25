import { parseQuery, matchRecord } from "./search.mjs";
import { readFileSync } from "node:fs";

const input = JSON.parse(readFileSync(0, "utf8"));
for (const item of input) {
  const parsed = parseQuery(item.query);
  const matches = parsed.ok ? matchRecord(parsed.node, item.record) : false;
  const words = (parsed.words || []).join("\t");
  process.stdout.write(`${parsed.ok ? "1" : "0"}\t${matches ? "1" : "0"}\t${words}\n`);
}
