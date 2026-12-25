import { buildElements } from "./graph.mjs";
import { readFileSync } from "node:fs";

const input = JSON.parse(readFileSync(0, "utf8"));
for (const item of input) {
  const built = buildElements(item);
  process.stdout.write([
    built.directed ? "1" : "0",
    String(built.nodes.length),
    String(built.skipped.length),
    built.edges.map(edge => edge.data.id).join("|")
  ].join("\t") + "\n");
}
