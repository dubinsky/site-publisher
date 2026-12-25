export function run() {
  var root = document.getElementById("site-search");
  if (!root) return;
  var form = root.querySelector(".site-search-filters");
  var yearSelect = form.querySelector('select[name="year"]');
  var archiveSelect = form.querySelector('select[name="archive"]');
  var langSelect = form.querySelector('select[name="lang"]');
  var status = document.getElementById("site-search-status");
  var hits = document.getElementById("site-search-hits");
  var typeQuery = root.getAttribute("data-type-query") || "";
  var noMatches = root.getAttribute("data-none") || "";
  var couldNotLoad = root.getAttribute("data-load-failed") || "";
  var overflow = root.getAttribute("data-overflow") || "";
  var count = root.getAttribute("data-count") || "";
  var kinds = {};
  var kindPrefix = "data-kind-";
  for (var i = 0; i < root.attributes.length; i++) {
    var attr = root.attributes[i];
    if (attr.name.indexOf(kindPrefix) === 0)
      kinds[attr.name.substring(kindPrefix.length)] = attr.value;
  }
  var params = new URLSearchParams(location.search);
  var q = params.get("q") || "";
  var year = params.get("year") || "";
  var archive = params.get("archive") || "";
  var lang = params.get("lang") || "";
  // Same page-level language as SearchQuery.scala. A blank query is not a search.
  var parsed = parseQuery(q);
  var tokens = parsed.words;
  var records = [];
  form.addEventListener("change", applyFilters);
  form.addEventListener("submit", function (event) {
    event.preventDefault();
    applyFilters();
  });
  fetch("/search.json").then(function (response) {
    if (!response.ok) throw new Error("search.json " + response.status);
    return response.json();
  }).then(function (data) {
    records = data.records || [];
    records.forEach(function (record) {
      record._tokens = tokenList(record.text || "");
    });
    fillSelect(yearSelect, yearOptions(records), year);
    fillSelect(archiveSelect, archiveOptions(records), archive);
    fillSelect(langSelect, langOptions(records), lang);
    render();
  }).catch(function (err) {
    console.warn(err);
    setStatus(couldNotLoad);
  });

  function setStatus(text) {
    if (status) status.textContent = text;
  }

  function applyFilters() {
    year = readSelect(yearSelect);
    archive = readSelect(archiveSelect);
    lang = readSelect(langSelect);
    var next = new URLSearchParams();
    if (q) next.set("q", q);
    if (year) next.set("year", year);
    if (archive) next.set("archive", archive);
    if (lang) next.set("lang", lang);
    var qs = next.toString();
    history.replaceState(null, "", location.pathname + (qs ? "?" + qs : "") + location.hash);
    render();
  }

  function readSelect(select) {
    if (!select || select.selectedIndex <= 0) return "";
    return select.value;
  }

  function render() {
    while (hits.firstChild) hits.removeChild(hits.firstChild);
    if (!q.trim()) {
      setStatus(typeQuery);
      return;
    }
    if (!parsed.ok) {
      setStatus(noMatches);
      return;
    }
    var matched = records.filter(matches);
    var shown = matched.slice(0, 100);
    if (matched.length === 0) setStatus(noMatches);
    else if (matched.length > 100) setStatus(overflow.replace("{n}", String(matched.length)));
    else setStatus(count.replace("{n}", String(matched.length)));
    shown.forEach(function (record) { hits.appendChild(row(record)); });
  }

  function matches(record) {
    if (!matchNode(parsed.node, record, { kind: "text", tokens: record._tokens || [] })) return false;
    if (year && (record.years || []).indexOf(Number(year)) < 0) return false;
    if (archive && record.archive !== archive) return false;
    if (lang && record.lang !== lang) return false;
    return true;
  }

  function row(record) {
    var item = document.createElement("li");
    var heading = document.createElement("p");
    heading.className = "site-search-title";
    var anchor = document.createElement("a");
    anchor.href = record.href;
    if (record.target) anchor.target = record.target;
    anchor.appendChild(document.createTextNode(record.path ? record.path : (record.title || "")));
    heading.appendChild(anchor);
    item.appendChild(heading);
    var meta = document.createElement("p");
    meta.className = "site-search-meta";
    meta.appendChild(document.createTextNode([record.date || "", kindWord(record.kind)].filter(Boolean).join(" · ")));
    item.appendChild(meta);
    var snippet = document.createElement("p");
    snippet.className = "site-search-snippet";
    appendSnippet(snippet, record.text || "");
    item.appendChild(snippet);
    return item;
  }

  function kindWord(kind) {
    return kinds[kind] || kind || "";
  }

  // Required example: stored text "На" is marked when the query is "на" (original offsets, 40 before and 80 after).
  function appendSnippet(parent, text) {
    var spans = tokenSpans(text);
    var hit = null;
    var i = 0;
    while (i < spans.length) {
      if (tokens.indexOf(matchKey(spans[i].raw)) >= 0) { hit = spans[i]; break; }
      i += 1;
    }
    if (!hit) {
      parent.appendChild(document.createTextNode(text.slice(0, 120)));
      return;
    }
    var cutStart = Math.max(0, hit.start - 40);
    var cutEnd = Math.min(text.length, hit.end + 80);
    var start = expandStart(text, cutStart);
    var end = expandEnd(text, cutEnd);
    if (start > 0) parent.appendChild(document.createTextNode("…"));
    parent.appendChild(document.createTextNode(text.slice(start, hit.start)));
    var mark = document.createElement("mark");
    mark.appendChild(document.createTextNode(text.slice(hit.start, hit.end)));
    parent.appendChild(mark);
    parent.appendChild(document.createTextNode(text.slice(hit.end, end)));
    if (end < text.length) parent.appendChild(document.createTextNode("…"));
  }

  function expandStart(text, index) {
    var i = index;
    if (i <= 0 || isSpace(text.charAt(i)) || isSpace(text.charAt(i - 1))) return Math.max(0, i);
    while (i > 0 && !isSpace(text.charAt(i - 1))) i -= 1;
    return i;
  }

  function expandEnd(text, index) {
    var i = index;
    if (i >= text.length || isSpace(text.charAt(i)) || (i > 0 && isSpace(text.charAt(i - 1)))) return Math.min(text.length, i);
    while (i < text.length && !isSpace(text.charAt(i))) i += 1;
    return i;
  }

  function isSpace(ch) {
    return /\s/.test(ch);
  }
}

function tokenSpans(text) {
  return Array.from(text.matchAll(/[\p{L}\p{N}\p{M}]+/gu), function (match) {
    return { start: match.index, end: match.index + match[0].length, raw: match[0] };
  });
}

function matchKey(text) {
  return String(text || "").toLowerCase().replace(/\p{M}/gu, "");
}

function tokenList(text) {
  return String(text || "").toLowerCase().split(/[^\p{L}\p{N}\p{M}]+/u)
    .map(matchKey)
    .filter(function (part) { return part; });
}

// Grammar matches SearchQuery.scala. Operators stick to the colon: `task-todo:call`.
export function parseQuery(text) {
  if (!text || !String(text).trim()) return { ok: false, node: null, words: [] };
  var parsed = parseOr(String(text));
  if (!parsed.ok) return { ok: false, node: null, words: [] };
  var left = skip(parsed.rest);
  if (!left) return { ok: true, node: parsed.node, words: wordsOf(parsed.node) };
  return { ok: false, node: null, words: [] };
}

export function matchRecord(node, record) {
  return matchNode(node, record, { kind: "text", tokens: record._tokens || tokenList(record.text || "") });
}

function parseOr(text) {
  var first = parseAnd(text);
  if (!first.ok) return first;
  var nodes = [first.node];
  var rest = first.rest;
  while (peekOr(rest)) {
    var next = parseAnd(dropOr(rest));
    if (!next.ok) return next;
    nodes.push(next.node);
    rest = next.rest;
  }
  return { ok: true, node: nodes.length === 1 ? nodes[0] : { kind: "or", nodes: nodes }, rest: skip(rest) };
}

function parseAnd(text) {
  var nodes = [];
  var rest = text;
  while (true) {
    var skipped = skip(rest);
    if (!skipped || skipped.charAt(0) === ")" || peekOr(skipped)) {
      if (!nodes.length) return { ok: false };
      return { ok: true, node: nodes.length === 1 ? nodes[0] : { kind: "and", nodes: nodes }, rest: skipped };
    }
    var atom = parseAtom(skipped);
    if (!atom.ok) return atom;
    nodes.push(atom.node);
    rest = atom.rest;
  }
}

function parseAtom(text) {
  var skipped = skip(text);
  if (skipped.charAt(0) === "(") return parseGroup(skipped.substring(1));
  if (skipped.charAt(0) === "\"") {
    var quoted = parseQuoted(skipped.substring(1));
    if (!quoted.ok) return quoted;
    return { ok: true, node: phraseNode(quoted.raw), rest: quoted.rest };
  }
  if (skipped.charAt(0) === "-" && boundaryAfterDash(skipped)) {
    var negated = parseAtom(skipped.substring(1));
    if (!negated.ok) return negated;
    return { ok: true, node: { kind: "not", node: negated.node }, rest: negated.rest };
  }
  var lexeme = readLexeme(skipped);
  var negatedLexeme = lexeme.text.charAt(0) === "-" && lexeme.text.length > 1;
  var body = negatedLexeme ? lexeme.text.substring(1) : lexeme.text;
  var node = lexemeNode(body, lexeme.rest);
  if (!node.ok) return node;
  if (negatedLexeme) node = { ok: true, node: { kind: "not", node: node.node }, rest: node.rest };
  return node;
}

function parseGroup(text) {
  var inner = parseOr(text);
  if (!inner.ok) return inner;
  var skipped = skip(inner.rest);
  if (skipped.charAt(0) !== ")") return { ok: false };
  return { ok: true, node: inner.node, rest: skipped.substring(1) };
}

function lexemeNode(body, rest) {
  var split = operatorSplit(body);
  if (!split) return { ok: true, node: bare(body), rest: rest };
  if (split.inline) return { ok: true, node: { kind: "in", field: split.field, node: inlineNode(split.field, split.inline) }, rest: rest };
  var skipped = skip(rest);
  if (skipped.charAt(0) === "(") {
    var group = parseGroup(skipped.substring(1));
    if (!group.ok) return group;
    return { ok: true, node: { kind: "in", field: split.field, node: group.node }, rest: group.rest };
  }
  if (skipped.charAt(0) === "\"") {
    var quoted = parseQuoted(skipped.substring(1));
    if (!quoted.ok) return quoted;
    return { ok: true, node: { kind: "in", field: split.field, node: quotedArgument(split.field, quoted.raw) }, rest: quoted.rest };
  }
  return { ok: true, node: { kind: "in", field: split.field, node: { kind: "any" } }, rest: rest };
}

function operatorSplit(body) {
  var colon = body.indexOf(":");
  if (colon <= 0) return null;
  var field = fieldOf(body.substring(0, colon));
  if (!field) return null;
  return { field: field, inline: body.substring(colon + 1) };
}

function fieldOf(name) {
  switch (name.toLowerCase()) {
    case "file": return "file";
    case "path": return "path";
    case "tag": return "tag";
    case "task": return "task";
    case "task-todo": return "task-todo";
    case "task-done": return "task-done";
    default: return "";
  }
}

function inlineNode(field, raw) {
  if (field === "file" || field === "path") return { kind: "substr", text: raw };
  if (field === "tag") return { kind: "word", text: raw };
  return bare(raw);
}

function quotedArgument(field, raw) {
  if (field === "file" || field === "path" || field === "tag") return { kind: "substr", text: raw };
  return phraseNode(raw);
}

function phraseNode(raw) {
  var parts = tokenList(raw);
  if (!parts.length) return { kind: "word", text: "" };
  return { kind: "phrase", tokens: parts, raw: raw };
}

function bare(body) {
  var parts = tokenList(body);
  if (!parts.length) return { kind: "word", text: "" };
  if (parts.length === 1) return { kind: "word", text: parts[0] };
  return { kind: "and", nodes: parts.map(function (part) { return { kind: "word", text: part }; }) };
}

function boundaryAfterDash(text) {
  if (text.length === 1) return true;
  var next = text.charAt(1);
  return /\s/.test(next) || next === "(" || next === ")" || next === "\"";
}

function peekOr(text) {
  return readLexeme(skip(text)).text === "OR";
}

function dropOr(text) {
  return readLexeme(skip(text)).rest;
}

function readLexeme(text) {
  var i = 0;
  while (i < text.length) {
    var ch = text.charAt(i);
    if (/\s/.test(ch) || ch === "(" || ch === ")" || ch === "\"") break;
    i += 1;
  }
  return { text: text.substring(0, i), rest: text.substring(i) };
}

function skip(text) {
  return String(text || "").replace(/^\s+/, "");
}

function parseQuoted(text) {
  var acc = "";
  var i = 0;
  while (i < text.length) {
    if (text.charAt(i) === "\\" && text.charAt(i + 1) === "\"") {
      acc += "\"";
      i += 2;
    } else if (text.charAt(i) === "\"") {
      return { ok: true, raw: acc, rest: text.substring(i + 1) };
    } else {
      acc += text.charAt(i);
      i += 1;
    }
  }
  return { ok: false };
}

function wordsOf(node) {
  var words = [];
  function loop(current, skipped) {
    if (!current) return;
    if (current.kind === "not") { loop(current.node, true); return; }
    if (current.kind === "in" && (current.field === "file" || current.field === "path")) return;
    if (current.kind === "in") { loop(current.node, skipped); return; }
    if (current.kind === "and" || current.kind === "or") {
      current.nodes.forEach(function (child) { loop(child, skipped); });
      return;
    }
    if (skipped) return;
    if (current.kind === "word" && current.text) words.push(current.text);
    if (current.kind === "phrase") current.tokens.forEach(function (part) { words.push(part); });
  }
  loop(node, false);
  return words;
}

function matchNode(node, record, mode) {
  if (!node) return false;
  if (node.kind === "any") return true;
  if (node.kind === "not") return !matchNode(node.node, record, mode);
  if (node.kind === "and") {
    var i = 0;
    while (i < node.nodes.length) {
      if (!matchNode(node.nodes[i], record, mode)) return false;
      i += 1;
    }
    return true;
  }
  if (node.kind === "or") {
    var j = 0;
    while (j < node.nodes.length) {
      if (matchNode(node.nodes[j], record, mode)) return true;
      j += 1;
    }
    return false;
  }
  if (node.kind === "word") return wordHit(node.text, mode);
  if (node.kind === "phrase") return phraseHit(node, mode);
  if (node.kind === "substr") return substrHit(node.text, mode);
  if (node.kind === "in") return inHit(node, record);
  return false;
}

function wordHit(text, mode) {
  if (mode.kind === "text") return !!text && mode.tokens.indexOf(text) >= 0;
  if (mode.kind === "substr") return mode.haystack.indexOf(matchKey(text)) >= 0;
  return tagHit(mode.tags, text);
}

function phraseHit(node, mode) {
  if (mode.kind === "text") return node.tokens.length > 0 && contiguous(mode.tokens, node.tokens);
  if (mode.kind === "substr") return mode.haystack.indexOf(matchKey(node.raw)) >= 0;
  return tagHit(mode.tags, node.raw);
}

function substrHit(text, mode) {
  var needle = matchKey(text);
  if (!needle) return false;
  if (mode.kind === "substr") return mode.haystack.indexOf(needle) >= 0;
  if (mode.kind === "tag") return tagHit(mode.tags, text);
  return mode.tokens.indexOf(needle) >= 0;
}

function inHit(node, record) {
  if (node.field === "file") {
    return matchNode(node.node, record, { kind: "substr", haystack: matchKey(record.file || "") });
  }
  if (node.field === "path") {
    return matchNode(node.node, record, { kind: "substr", haystack: matchKey(record.source || "") });
  }
  if (node.field === "tag") {
    return matchNode(node.node, record, { kind: "tag", tags: (record.tags || []).map(normalizeTag) });
  }
  var tasks = record.tasks || [];
  var k = 0;
  while (k < tasks.length) {
    var task = tasks[k];
    var open = node.field === "task" || (node.field === "task-todo" && !task.done) || (node.field === "task-done" && task.done);
    if (open && matchNode(node.node, record, { kind: "text", tokens: tokenList(task.text || "") })) return true;
    k += 1;
  }
  return false;
}

function tagHit(tags, query) {
  var wanted = normalizeTag(query);
  if (!wanted) return false;
  var i = 0;
  while (i < tags.length) {
    if (tags[i] === wanted || tags[i].indexOf(wanted + "/") === 0) return true;
    i += 1;
  }
  return false;
}

function normalizeTag(tag) {
  var trimmed = matchKey(String(tag || "").trim());
  if (trimmed.charAt(0) === "#") return trimmed.substring(1);
  return trimmed;
}

function contiguous(haystack, needle) {
  var i = 0;
  while (i + needle.length <= haystack.length) {
    var same = true;
    var j = 0;
    while (j < needle.length) {
      if (haystack[i + j] !== needle[j]) { same = false; break; }
      j += 1;
    }
    if (same) return true;
    i += 1;
  }
  return false;
}

function yearOptions(records) {
  var seen = Object.create(null);
  records.forEach(function (record) {
    (record.years || []).forEach(function (value) { seen[value] = true; });
  });
  return Object.keys(seen).map(Number).sort(function (a, b) { return a - b; }).map(function (value) {
    return { value: String(value), label: String(value) };
  });
}

function archiveOptions(records) {
  var byId = Object.create(null);
  records.forEach(function (record) {
    if (record.archive) byId[record.archive] = record.archiveLabel || record.archive;
  });
  return Object.keys(byId).map(function (id) {
    return { value: id, label: byId[id] };
  }).sort(function (a, b) {
    if (a.label < b.label) return -1;
    if (a.label > b.label) return 1;
    return 0;
  });
}

function langOptions(records) {
  var seen = Object.create(null);
  records.forEach(function (record) { if (record.lang) seen[record.lang] = true; });
  return Object.keys(seen).sort().map(function (code) { return { value: code, label: code }; });
}

function fillSelect(select, options, selected) {
  var allLabel = select.options.length ? select.options[0].textContent : "";
  while (select.firstChild) select.removeChild(select.firstChild);
  addOption(select, "", allLabel, !selected);
  options.forEach(function (option) {
    addOption(select, option.value, option.label, option.value === selected);
  });
}

function addOption(select, value, label, selected) {
  var option = document.createElement("option");
  option.value = value;
  option.appendChild(document.createTextNode(label));
  if (selected) option.selected = true;
  select.appendChild(option);
}
