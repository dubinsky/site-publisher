var FORCE_MAX = 400;
var CONCENTRIC_AFTER = 2000;

// Up to FORCE_MAX nodes the edges are directed, drawn with an arrowhead, and a pair of opposite edges stays two edges.
// Above it the edges are haystack, which cannot carry an arrowhead, so opposite edges of one kind collapse into one.
// An edge whose source or target is not a node would make Cytoscape throw and blank the graph: it is skipped.
export function buildElements(data) {
  var nodeData = data.nodes || [];
  var directed = nodeData.length <= FORCE_MAX;
  var ids = Object.create(null);
  var nodes = nodeData.map(function (node) {
    ids[node.id] = true;
    return {
      data: {
        id: node.id,
        label: node.title,
        href: node.href,
        target: node.target || "",
        kind: node.kind
      }
    };
  });
  var seen = Object.create(null);
  var edges = [];
  var skipped = [];
  (data.edges || []).forEach(function (edge) {
    var a = edge.source;
    var b = edge.target;
    if (!ids[a] || !ids[b]) {
      skipped.push(edge);
      return;
    }
    var pair = directed ? a + "->" + b : [a, b].sort().join("~");
    var id = pair + ":" + edge.kind;
    if (seen[id]) return;
    seen[id] = true;
    edges.push({ data: { id: id, source: a, target: b, kind: edge.kind } });
  });
  return { nodes: nodes, edges: edges, skipped: skipped, directed: directed };
}

export function run(cytoscape) {
  var container = document.getElementById("site-graph");
  if (!container) return;

  var search = document.getElementById("site-graph-search");
  var orphans = document.getElementById("site-graph-orphans");
  var status = document.getElementById("site-graph-status");
  var loadFailed = status ? (status.getAttribute("data-load-failed") || "") : "";
  var statusPattern = status ? (status.getAttribute("data-status") || "") : "";
  var largeNote = status ? (status.getAttribute("data-large") || "") : "";
  var plural = status ? (status.getAttribute("data-plural") || "") : "";

  // Spec: org.podval.metadata.Language.pluralCategory
  function pluralCategory(lang, n) {
    if (lang === "fr") return n === 0 || n === 1 ? "one" : "other";
    if (lang === "ru") return russianCategory(n);
    if (lang === "pl") return polishCategory(n);
    if (lang === "lt") return lithuanianCategory(n);
    if (lang === "he") {
      if (n === 1) return "one";
      if (n === 2) return "two";
      return "other";
    }
    return n === 1 ? "one" : "other";
  }

  function russianCategory(n) {
    var mod10 = n % 10;
    var mod100 = n % 100;
    if (mod10 === 1 && mod100 !== 11) return "one";
    if (mod10 >= 2 && mod10 <= 4 && (mod100 < 12 || mod100 > 14)) return "few";
    return "many";
  }

  function polishCategory(n) {
    var mod10 = n % 10;
    var mod100 = n % 100;
    if (n === 1) return "one";
    if (mod10 >= 2 && mod10 <= 4 && (mod100 < 12 || mod100 > 14)) return "few";
    return "many";
  }

  function lithuanianCategory(n) {
    var mod10 = n % 10;
    var mod100 = n % 100;
    var teen = mod100 >= 11 && mod100 <= 19;
    if (mod10 === 1 && !teen) return "one";
    if (mod10 >= 2 && mod10 <= 9 && !teen) return "few";
    return "many";
  }

  function cardinalForm(kind, count) {
    var category = pluralCategory(plural, count);
    var value = status.getAttribute("data-" + kind + "-" + category);
    if (!value) {
      console.warn("graph status: missing data-" + kind + "-" + category);
      value = status.getAttribute("data-" + kind + "-one") || "";
    }
    return value;
  }

  fetch("/graph.json").then(function (response) {
    if (!response.ok) throw new Error("graph.json " + response.status);
    return response.json();
  }).then(function (data) {
    start(data);
  }).catch(function (err) {
    console.warn(err);
    if (status) status.textContent = loadFailed;
  });

  function layoutFor(n) {
    if (n > CONCENTRIC_AFTER) return { name: "concentric", animate: false };
    if (n > FORCE_MAX) return { name: "cose", animate: false, refresh: 0 };
    return { name: "cose", animate: true };
  }

  function start(data) {
    var built = buildElements(data);
    if (built.skipped.length) {
      console.warn(
        "graph: skipped " + built.skipped.length + " edge(s) with a missing endpoint, e.g. " +
        built.skipped.slice(0, 3).map(function (edge) { return edge.source + " -> " + edge.target; }).join("; ")
      );
    }
    var elements = built.nodes.concat(built.edges);
    var n = built.nodes.length;
    function cssColor(name) {
      var probe = document.createElement("span");
      probe.style.color = "var(" + name + ")";
      document.body.appendChild(probe);
      var value = getComputedStyle(probe).color;
      probe.remove();
      return value;
    }

    function paintGraph(cy) {
      cy.style()
        .selector("node")
        .style({
          color: cssColor("--graph-label-color"),
          "background-color": cssColor("--graph-node-color")
        })
        .selector("edge")
        .style({
          "line-color": cssColor("--graph-edge-color"),
          "target-arrow-color": cssColor("--graph-edge-color")
        })
        .update();
    }

    var cy = cytoscape({
      container: container,
      elements: elements,
      layout: layoutFor(n),
      wheelSensitivity: 0.3,
      style: [
        {
          selector: "node",
          style: {
            label: "data(label)",
            "font-size": 10,
            "text-valign": "bottom",
            "text-margin-y": 4,
            color: cssColor("--graph-label-color"),
            "background-color": cssColor("--graph-node-color"),
            width: 16,
            height: 16
          }
        },
        {
          selector: "edge",
          style: built.directed ? {
            width: 1.5,
            "line-color": cssColor("--graph-edge-color"),
            "target-arrow-color": cssColor("--graph-edge-color"),
            "target-arrow-shape": "triangle",
            "arrow-scale": 0.8,
            "curve-style": "bezier"
          } : {
            width: 1.5,
            "line-color": cssColor("--graph-edge-color"),
            "curve-style": "haystack",
            "haystack-radius": 0.6
          }
        },
        { selector: ".faded", style: { opacity: 0.15 } },
        { selector: ".hidden", style: { display: "none" } }
      ]
    });

    cy.nodes().forEach(function (node) {
      var degree = node.degree();
      var size = 12 + Math.min(degree, 12) * 2;
      node.style({ width: size, height: size });
    });

    var edgeCount = cy.edges().length;
    var note = n > CONCENTRIC_AFTER && largeNote ? " " + largeNote : "";
    if (status) {
      status.textContent = statusPattern
        .replace("{nodes}", cardinalForm("node", n))
        .replace("{edges}", cardinalForm("edge", edgeCount))
        .replace("{n}", String(n))
        .replace("{e}", String(edgeCount)) + note;
    }

    cy.one("layoutstop", function () {
      cy.fit(undefined, 24);
      cy.stop();
    });

    cy.on("tap", "node", function (evt) {
      var d = evt.target.data();
      if (!d.href) return;
      if (d.target === "_blank") window.open(d.href, d.target, "noopener");
      else if (d.target) window.open(d.href, d.target);
      else location.assign(d.href);
    });

    cy.on("mouseover", "node", function (evt) {
      var neighborhood = evt.target.closedNeighborhood();
      cy.elements().addClass("faded");
      neighborhood.removeClass("faded");
    });
    cy.on("mouseout", "node", function () {
      cy.elements().removeClass("faded");
    });

    function applyFilters() {
      var q = ((search && search.value) || "").toLowerCase();
      var showOrphans = !orphans || orphans.checked;
      cy.nodes().forEach(function (node) {
        var hide = false;
        if (q && String(node.data("label")).toLowerCase().indexOf(q) < 0) hide = true;
        if (!showOrphans && node.degree() === 0) hide = true;
        node.toggleClass("hidden", hide);
      });
      cy.edges().forEach(function (edge) {
        edge.toggleClass("hidden", edge.source().hasClass("hidden") || edge.target().hasClass("hidden"));
      });
    }

    if (search) search.addEventListener("input", applyFilters);
    if (orphans) orphans.addEventListener("change", applyFilters);
    document.documentElement.addEventListener("site-color-scheme", function () {
      paintGraph(cy);
    });

    function fromTyping(event) {
      var target = event.target;
      if (!target || target.nodeType !== 1) return false;
      var tag = target.tagName;
      return tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT" || target.isContentEditable;
    }

    document.addEventListener("keydown", function (e) {
      if (e.key === "/" && search && document.activeElement !== search) {
        if (e.altKey || e.ctrlKey || e.metaKey || e.shiftKey || fromTyping(e)) return;
        e.preventDefault();
        search.focus();
      }
      if (e.key === "Escape") {
        if (search) search.value = "";
        applyFilters();
        cy.elements().removeClass("faded");
      }
    });
  }
}
