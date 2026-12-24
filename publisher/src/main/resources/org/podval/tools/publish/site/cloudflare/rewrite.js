import { languageCodes } from "./language-codes.js";

// Mirrors org.podval.tools.publish.site.CollectionAliases.rewrite / Path.fromHref / FacsimilePages.inboundRemainder / org.podval.tools.publish.path.FileName.

const languageCodeSet = new Set(languageCodes);

// `url.pathname` still holds the percent-encoding (`%3F`, `%20`, `%25`, UTF-8 bytes).
// Decode each segment once. A `%` that is not a UTF-8 escape fails the whole path,
// and the worker then leaves the request for the host.
export function decodedPathname(pathname) {
  if (pathname == null) return null;
  try {
    // Keep a decoded slash inside the segment so the later split on `/` cannot invent a separator.
    return String(pathname).split("/").map((segment) => decodeURIComponent(segment).replaceAll("/", "%2F")).join("/");
  } catch (e) {
    return null;
  }
}

// Same set as org.podval.tools.publish.path.Href.publishedExtensions.
const publishedExtensions = new Set([
  "html", "md", "markdown", "adoc", "asciidoc", "xml",
  "jpg", "jpeg", "png", "gif", "webp", "svg", "ico",
  "ogg", "mp3", "wav", "m4a", "mp4", "webm", "ogv", "m4v", "pdf",
  "json", "txt", "css", "js",
  "yaml", "yml",
  "pgp", "gpg", "pub"
]);

// Same reserved set as org.podval.tools.publish.path.UrlPath.encodePath.
const punctuation = new Set([" ", "?", "#", "%", "\"", "<", ">", "\\", "`", "{", "}", "|", "^"].map((ch) => ch.codePointAt(0)));

function reserved(cp) {
  return cp <= 0x1f || cp === 0x7f || punctuation.has(cp);
}

function encodeSegment(segment) {
  let out = "";
  for (const ch of segment) {
    const cp = ch.codePointAt(0);
    if (reserved(cp)) {
      const bytes = new TextEncoder().encode(ch);
      for (const b of bytes) out += "%" + b.toString(16).toUpperCase().padStart(2, "0");
    } else out += ch;
  }
  return out;
}

export function encodePath(path) {
  return String(path).split("/").map(encodeSegment).join("/");
}

export function parsePath(pathname) {
  const segments = String(pathname).split("/").map((s) => s.trim()).filter((s) => s.length > 0);
  if (segments.length === 0) return { path: [], extension: null };
  const last = segments[segments.length - 1];
  const dot = last.lastIndexOf(".");
  if (dot <= 0) return { path: segments, extension: null };
  const ext = last.slice(dot + 1);
  // Empty (`foo.`) and digit-only (`255.2`) suffixes stay in the name.
  // ASCII digits on purpose: `255.٢` is one name in Scala and an extension here.
  // An ASCII suffix that is not a published file type stays in the name (`v1.2b`, `Scala 3.5 notes`).
  const ascii = [...ext].every((c) => c.charCodeAt(0) <= 0x7f);
  if (
    ext.length === 0 ||
    [...ext].every((c) => c >= "0" && c <= "9") ||
    (ascii && !publishedExtensions.has(ext.toLowerCase()))
  ) {
    return { path: segments, extension: null };
  }
  return { path: [...segments.slice(0, -1), last.slice(0, dot)], extension: ext };
}

function normalize(segments) {
  const acc = [];
  for (const seg of segments) {
    if (seg === ".") continue;
    if (seg === "..") {
      if (acc.length > 0) acc.pop();
    } else acc.push(seg);
  }
  return acc;
}

export function fileBase(name) {
  if (name.endsWith("+reg")) return fileBase(name.slice(0, -"+reg".length));
  const tail = name.slice(-3);
  if (tail.length === 3 && tail.startsWith("-") && languageCodeSet.has(tail.slice(1))) {
    return name.slice(0, -3);
  }
  return name;
}

export function inboundFacsimile(remainder) {
  if (remainder.length === 2 && remainder[0] === "facsimile" && remainder[1].length > 0) {
    return [remainder[1], "facsimile"];
  }
  return remainder;
}

export function originalFacsimile(remainder) {
  if (remainder.length === 2 && remainder[1] === "facsimile") {
    // `doc-ru+reg` serves the same viewer as `doc`. `+reg` is not a language.
    return [fileBase(remainder[0]), "facsimile"];
  }
  return remainder;
}

export function rewritePath(pathname, aliases) {
  const parsed = parsePath(pathname);
  const table = aliases?.aliases ?? aliases ?? [];
  let best = null;
  for (const entry of table) {
    const from = entry.from;
    if (from.length === 0 || from.length > parsed.path.length) continue;
    if (!from.every((seg, i) => parsed.path[i] === seg)) continue;
    if (!best || from.length > best.from.length) best = entry;
  }
  if (!best) return null;
  const remainder = parsed.path.slice(best.from.length);
  const segs = originalFacsimile(inboundFacsimile(remainder));
  if (segs.length === 0) {
    const index = best.index ?? { path: best.to, extension: "html" };
    const indexExtension = index.extension ?? null;
    // `/search` is the page. `/search.json` is the index file, not that page.
    if (parsed.extension != null && parsed.extension !== indexExtension) return null;
    const extension = index.extension ?? "html";
    const base = "/" + (index.path ?? []).join("/");
    return extension ? `${base}.${extension}` : base;
  }
  if (best.to == null) return null;
  const extension = parsed.extension ?? "html";
  // Prefix match uses the raw path. Normalize only the joined target.
  const path = normalize(best.to.concat(segs));
  const base = "/" + path.join("/");
  return extension ? `${base}.${extension}` : base;
}

// `/name/index.html` is `/name/`. `archive-index.html` is a different file.
function directoryUrl(filePath) {
  const indexFile = "/index.html";
  if (!filePath.endsWith(indexFile)) return filePath;
  return filePath.slice(0, -"index.html".length);
}

// `/col/sub/` rewrites to `/col/sub.html`, so it is not a URL to send `/col/sub/index.html` to.
function isStableDirectory(dir, aliases) {
  const again = rewritePath(dir, aliases);
  if (again == null) return true;
  return directoryUrl(again) === dir;
}

export function redirectTarget(pathname, aliases) {
  const rewritten = rewritePath(pathname, aliases);
  if (rewritten == null) return null;
  const asDirectory = directoryUrl(rewritten);
  const target = asDirectory !== rewritten && isStableDirectory(asDirectory, aliases)
    ? asDirectory
    : rewritten;
  if (target === pathname) return null;
  return target;
}
