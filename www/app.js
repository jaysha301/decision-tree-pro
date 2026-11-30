/* Decision Tree Pro: tooltips from the shared glossary, tree node selection,
   column-role edits and level ordering. No numbers are computed here. */
(function () {
  "use strict";
  function coarse() { return (window.matchMedia && window.matchMedia("(pointer: coarse)").matches) || window.innerWidth < 768; }
  function send(name, val) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, val, { priority: "event" }); }
  var AUTO = [[".collapse-toggle", "sidebar_toggle"], [".navbar-toggler", "menu"], [".navbar-toggle", "menu"], [".modebar", "chart_tools"], [".dataTables_paginate", "page_nav"], [".dt-paging", "page_nav"]];
  function autoKeys(root) {
    if (!window.DTP_GLOSS) return;
    AUTO.forEach(function (a) {
      Array.prototype.forEach.call((root || document).querySelectorAll(a[0]), function (el) {
        if (el.hasAttribute("data-gloss")) return;
        el.setAttribute("data-gloss", a[1]); el.setAttribute("data-bs-title", window.DTP_GLOSS[a[1]]); el.classList.add("gtip");
      });
    });
  }
  function initTips(root) {
    autoKeys(root);
    if (!window.bootstrap || !bootstrap.Tooltip) return;
    var els = (root || document).querySelectorAll(".gtip[data-bs-title]");
    Array.prototype.forEach.call(els, function (el) {
      if (el._dtpTip) return;
      var isCtl = el.matches("button, .btn, .form-group, .shiny-input-container, select, a");
      var trig = coarse() ? (isCtl ? "manual" : "click") : "hover focus";
      try { el._dtpTip = new bootstrap.Tooltip(el, { trigger: trig, container: "body", placement: "auto", html: false }); } catch (e) {}
      if (coarse() && isCtl) {
        var t;
        el.addEventListener("touchstart", function () { t = setTimeout(function () { el._dtpTip.show(); setTimeout(function () { el._dtpTip.hide(); }, 2500); }, 450); }, { passive: true });
        el.addEventListener("touchend", function () { clearTimeout(t); }, { passive: true });
      }
    });
  }
  document.addEventListener("click", function (e) {
    var n = e.target.closest && e.target.closest(".nbox[data-node]");
    if (n) send("sel_node", n.getAttribute("data-node"));
    var m = e.target.closest && e.target.closest(".lvl-move");
    if (m) send("lvl_move", { col: m.getAttribute("data-col"), idx: m.getAttribute("data-idx"), dir: m.getAttribute("data-dir"), nonce: Math.random() });
    if (coarse() && !(e.target.closest && e.target.closest(".gtip"))) {
      Array.prototype.forEach.call(document.querySelectorAll(".gtip"), function (el) { if (el._dtpTip) el._dtpTip.hide(); });
    }
  });
  document.addEventListener("keydown", function (e) {
    if (e.key !== "Enter" && e.key !== " ") return;
    var n = e.target.closest && e.target.closest(".nbox[data-node]");
    if (n) { e.preventDefault(); send("sel_node", n.getAttribute("data-node")); }
  });
  document.addEventListener("change", function (e) {
    var s = e.target;
    if (s.classList && s.classList.contains("spec-sel")) send("spec_edit", { col: s.getAttribute("data-col"), field: s.getAttribute("data-field"), value: s.value, nonce: Math.random() });
  });
  // ---- v1.2 node menu (right-click / long-press), drawer / bottom sheet ----
  var menuAnchor = null, suppressClick = false;
  function menuEl() { return document.getElementById("node-menu"); }
  function placeMenu() {
    var m = menuEl(); if (!m || !m.classList.contains("open") || !menuAnchor) return;
    var a = document.getElementById("node-" + menuAnchor); if (!a) return;
    var r = a.getBoundingClientRect(), vw = window.innerWidth, vh = window.innerHeight;
    var w = Math.min(620, vw - 16); m.style.width = w + "px";
    var left = Math.max(8, Math.min(r.left, vw - w - 8));
    var h = m.offsetHeight || 320, below = vh - r.bottom - 12, above = r.top - 12;
    var top = (below >= Math.min(h, 260) || below >= above) ? r.bottom + 6 : Math.max(8, r.top - Math.min(h, above) - 6);
    m.style.left = left + "px"; m.style.top = top + "px";
    m.style.maxHeight = Math.max(220, (top > r.top ? vh - top - 8 : r.top - top - 6)) + "px";
    m.setAttribute("data-anchor", JSON.stringify({ node: menuAnchor, left: r.left, top: r.top, bottom: r.bottom, right: r.right }));
  }
  function openMenu(nodeEl) {
    var id = nodeEl.getAttribute("data-node"), m = menuEl(); if (!m) return;
    menuAnchor = id; m.setAttribute("data-node", id); m.classList.add("open"); m.setAttribute("aria-hidden", "false");
    placeMenu(); send("ctx_node", { id: id, nonce: Math.random() });
  }
  function closeMenu() { var m = menuEl(); if (!m) return; m.classList.remove("open"); m.setAttribute("aria-hidden", "true"); menuAnchor = null; }
  function setDrawer(open) {
    var d = document.getElementById("node-drawer"); if (!d) return;
    d.classList.toggle("open", open); d.setAttribute("aria-hidden", open ? "false" : "true"); document.body.classList.toggle("drawer-open", open);
    var b = document.getElementById("btn_drawer"); if (b) b.setAttribute("aria-expanded", open ? "true" : "false");
    setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 250);
  }
  window.DTP = { openMenu: openMenu, closeMenu: closeMenu, setDrawer: setDrawer };
  document.addEventListener("contextmenu", function (e) {
    var n = e.target.closest && e.target.closest(".nbox[data-node]");
    if (n) { e.preventDefault(); openMenu(n); }
  });
  var lp = null;
  document.addEventListener("touchstart", function (e) {
    var n = e.target.closest && e.target.closest(".nbox[data-node]"); if (!n || e.touches.length !== 1) return;
    var t0 = e.touches[0]; lp = { x: t0.clientX, y: t0.clientY, timer: setTimeout(function () { lp = null; suppressClick = true; openMenu(n); setTimeout(function () { suppressClick = false; }, 700); }, 550) };
  }, { passive: true });
  document.addEventListener("touchmove", function (e) { if (!lp) return; var t = e.touches[0]; if (Math.abs(t.clientX - lp.x) > 10 || Math.abs(t.clientY - lp.y) > 10) { clearTimeout(lp.timer); lp = null; } }, { passive: true });
  document.addEventListener("touchend", function () { if (lp) { clearTimeout(lp.timer); lp = null; } }, { passive: true });
  document.addEventListener("click", function (e) {
    var t = e.target;
    if (suppressClick && t.closest && t.closest(".nbox")) { e.stopPropagation(); e.preventDefault(); return; }
    var m = menuEl(), node = m && m.getAttribute("data-node");
    var b = t.closest && t.closest(".menu-split[data-var]");
    if (b && !b.disabled) { send("menu_split", { node: node, var: b.getAttribute("data-var"), nonce: Math.random() }); return; }
    b = t.closest && t.closest(".menu-custom[data-var]");
    if (b && !b.disabled) { send("menu_custom", { node: node, var: b.getAttribute("data-var"), nonce: Math.random() }); return; }
    b = t.closest && t.closest(".menu-act[data-act]");
    if (b) { send("menu_action", { node: node, act: b.getAttribute("data-act"), nonce: Math.random() }); return; }
    if (t.closest && t.closest(".menu-close")) { closeMenu(); return; }
    b = t.closest && t.closest(".ss-lvl[data-level]");
    if (b) { send("ss_toggle", { level: b.getAttribute("data-level"), nonce: Math.random() }); return; }
    if (t.closest && t.closest("#btn_drawer")) { setDrawer(!document.getElementById("node-drawer").classList.contains("open")); return; }
    if (t.closest && t.closest(".drawer-close")) { setDrawer(false); return; }
    if (m && m.classList.contains("open") && !(t.closest && (t.closest("#node-menu") || t.closest(".modal")))) closeMenu();
  }, true);
  document.addEventListener("keydown", function (e) {
    if (e.key === "Escape") closeMenu();
    var n = e.target.closest && e.target.closest(".nbox[data-node]");
    if (n && (e.key === "ContextMenu" || (e.shiftKey && e.key === "F10"))) { e.preventDefault(); openMenu(n); }
  });
  window.addEventListener("resize", placeMenu);
  document.addEventListener("scroll", placeMenu, true);
  document.addEventListener("shiny:value", function (e) { if (e.name === "node_menu_ui") setTimeout(placeMenu, 30); if (e.name === "tree_html") setTimeout(placeMenu, 30); });
  document.addEventListener("DOMContentLoaded", function () {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler("dtp_menu", function (msg) { if (!msg.open) closeMenu(); });
      Shiny.addCustomMessageHandler("dtp_drawer", function (msg) { setDrawer(!!msg.open); });
    }
  });
  var pending = false;
  var mo = new MutationObserver(function () { if (pending) return; pending = true; setTimeout(function () { pending = false; initTips(document); }, 150); });
  document.addEventListener("DOMContentLoaded", function () { initTips(document); mo.observe(document.body, { childList: true, subtree: true }); });
})();
