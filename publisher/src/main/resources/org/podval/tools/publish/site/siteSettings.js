(function () {
  var html = document.documentElement;
  function words(attribute) {
    return (html.getAttribute(attribute) || "").split(/\s+/).filter(Boolean);
  }
  var defaultOff = words("data-settings-default-off");
  /* Checked unless the browser stored "0". The off state is a class, so no script still expands. */
  var defaultOn = words("data-settings-default-on");
  var apparatusModes = words("data-apparatus-modes");
  var colorSchemes = words("data-color-schemes");
  var presentApparatus = words("data-apparatus-names");
  var schemeKey = "color-scheme";

  function storageGet(key) {
    try { return localStorage.getItem(key); } catch (e) { return null; }
  }
  function storageSet(key, value) {
    try { localStorage.setItem(key, value); } catch (e) {}
  }

  function storedOrHead(list, value) {
    return list.slice(1).indexOf(value) !== -1 ? value : list[0];
  }

  function preference() {
    return storedOrHead(colorSchemes, storageGet(schemeKey));
  }

  function resolvedDark() {
    var chosen = preference();
    return chosen === "dark" ||
      (chosen === "system" && window.matchMedia("(prefers-color-scheme: dark)").matches);
  }

  function applyHighlight(dark) {
    var hljsDark = html.getAttribute("data-hljs-dark");
    var mediaOff = html.getAttribute("data-hljs-media-off");
    document.querySelectorAll("link[data-hljs-theme]").forEach(function (link) {
      var isDark = link.getAttribute("data-hljs-theme") === hljsDark;
      link.media = isDark === dark ? "all" : mediaOff;
    });
  }

  function applyScheme(notify) {
    var dark = resolvedDark();
    html.classList.toggle("color-scheme-dark", dark);
    applyHighlight(dark);
    if (notify) html.dispatchEvent(new Event("site-color-scheme"));
  }

  function isDefaultOn(name) {
    return defaultOn.indexOf(name) !== -1;
  }

  try {
    defaultOff.forEach(function (k) {
      if (storageGet(k) === "1") html.classList.add(k);
    });
    defaultOn.forEach(function (k) {
      if (storageGet(k) === "0") html.classList.add(k + "-off");
    });
  } catch (e) {}
  presentApparatus.forEach(function (name) {
    applyApparatus(name, storageGet(name));
  });
  applyScheme(false);

  var schemeQuery = window.matchMedia("(prefers-color-scheme: dark)");
  schemeQuery.addEventListener("change", function () {
    if (preference() === "system") applyScheme(true);
  });

  function apply(name, on) {
    if (isDefaultOn(name)) html.classList.toggle(name + "-off", !on);
    else html.classList.toggle(name, on);
    storageSet(name, on ? "1" : "0");
  }

  function applyApparatus(name, value) {
    html.classList.toggle(name + "-plain", value === "plain");
    html.classList.toggle(name + "-hidden", value === "hidden");
  }

  function apparatusMode(value) {
    return storedOrHead(apparatusModes, value);
  }

  function init() {
    document.querySelectorAll("[data-setting]").forEach(function (box) {
      var name = box.getAttribute("data-setting");
      if (!name) return;
      box.checked = isDefaultOn(name) ? storageGet(name) !== "0" : html.classList.contains(name);
      box.addEventListener("change", function () {
        apply(name, box.checked);
      });
    });

    var chosen = preference();
    document.querySelectorAll('input[name="color-scheme"]').forEach(function (radio) {
      radio.checked = radio.value === chosen;
      radio.addEventListener("change", function () {
        if (!radio.checked) return;
        storageSet(schemeKey, radio.value);
        applyScheme(true);
      });
    });

    presentApparatus.forEach(function (name) {
      var radios = document.querySelectorAll('input[name="' + name + '"]');
      if (!radios.length) return;
      var mode = apparatusMode(storageGet(name));
      radios.forEach(function (radio) {
        radio.checked = radio.value === mode;
        radio.addEventListener("change", function () {
          if (!radio.checked) return;
          storageSet(name, radio.value);
          applyApparatus(name, radio.value);
        });
      });
    });

    var settings = document.querySelector(".site-settings");
    var header = document.querySelector(".site-header");
    var navToggle = document.querySelector(".nav-toggle");

    function setNavOpen(open) {
      if (!header || !navToggle) return;
      header.classList.toggle("nav-open", open);
      navToggle.setAttribute("aria-expanded", open ? "true" : "false");
    }

    if (navToggle) {
      navToggle.addEventListener("click", function () {
        if (settings) settings.removeAttribute("open");
        setNavOpen(!header.classList.contains("nav-open"));
      });
    }

    if (settings) {
      settings.addEventListener("toggle", function () {
        if (settings.open) setNavOpen(false);
      });
    }

    document.addEventListener("click", function (e) {
      if (settings && !settings.contains(e.target)) settings.removeAttribute("open");
      if (header && navToggle && !header.contains(e.target)) setNavOpen(false);
    });
    document.addEventListener("keydown", function (e) {
      if (e.key !== "Escape") return;
      if (settings) settings.removeAttribute("open");
      setNavOpen(false);
    });

    clampVisibleTips();
  }

  var tipSelector = ".glossary-tip, .footnote-tip, .citation-tip, .date-tip, .gap-tip, .unclear-tip, .hand-tip, .pb-tip";
  var choiceTipSelector = "choice > expan, choice > corr, choice > reg";

  function visibleTips() {
    var tips = [];
    document.querySelectorAll(tipSelector + ", " + choiceTipSelector).forEach(function (tip) {
      if (getComputedStyle(tip).display === "none") return;
      if (getComputedStyle(tip).position !== "absolute") return;
      tips.push(tip);
    });
    return tips;
  }

  function resetTip(tip) {
    tip.style.left = "";
    tip.style.right = "";
    tip.style.transform = "";
    tip.style.maxWidth = "";
  }

  function clampTip(tip) {
    resetTip(tip);
    var pad = 12;
    var maxWidth = window.innerWidth - 2 * pad;
    if (tip.getBoundingClientRect().width > maxWidth) {
      tip.style.maxWidth = maxWidth + "px";
      tip.style.overflowX = "auto";
    }
    var rect = tip.getBoundingClientRect();
    var dx = 0;
    if (rect.right > window.innerWidth - pad) dx -= rect.right - (window.innerWidth - pad);
    if (rect.left + dx < pad) dx += pad - (rect.left + dx);
    if (dx !== 0) tip.style.transform = "translateX(" + dx + "px)";
  }

  function clampVisibleTips() {
    visibleTips().forEach(clampTip);
  }

  function scheduleClamp() {
    requestAnimationFrame(clampVisibleTips);
  }

  document.addEventListener("pointerover", scheduleClamp);
  document.addEventListener("focusin", scheduleClamp);
  document.addEventListener("pointerout", function () {
    requestAnimationFrame(function () {
      document.querySelectorAll(tipSelector + ", " + choiceTipSelector).forEach(function (tip) {
        if (getComputedStyle(tip).display === "none") {
          resetTip(tip);
          tip.style.overflowX = "";
        }
      });
    });
  });
  window.addEventListener("resize", scheduleClamp);

  window.addEventListener("beforeprint", expandPrintDetails);
  window.addEventListener("afterprint", restorePrintDetails);

  if (document.readyState === "loading")
    document.addEventListener("DOMContentLoaded", init);
  else
    init();

  var windowName = html.getAttribute("data-window-name");
  if (windowName) {
    window.name = windowName;
    window.addEventListener("beforeunload", function () {
      try {
        sessionStorage.setItem(window.location + "-scroll", String(scrollY()));
      } catch (e) {}
    });
    if (!window.location.hash) {
      try {
        var saved = sessionStorage.getItem(window.location + "-scroll");
        if (saved) {
          setTimeout(function () { setScrollY(saved); }, 100);
        }
      } catch (e) {}
    } else {
      setTimeout(function () {
        var hash = window.location.hash;
        if (!hash || hash.length < 2) return;
        var id = hash.slice(1);
        try { id = decodeURIComponent(id); } catch (e) {}
        var h = document.getElementById(id);
        if (h) h.scrollIntoView();
      }, 100);
    }
  }

  function scrollPane() {
    return document.querySelector("html.facsimile .facsimile-scroller");
  }
  function scrollY() {
    var el = scrollPane();
    return el ? el.scrollTop : window.scrollY;
  }
  function setScrollY(y) {
    var el = scrollPane();
    if (el) el.scrollTop = Number(y);
    else window.scrollTo(0, Number(y));
  }
})();
