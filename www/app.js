/* Decision Tree Pro: tooltips from the shared glossary, tree node selection,
   column-role edits and level ordering. No numbers are computed here. */
(function () {
  "use strict";
  function coarse() { return (window.matchMedia && window.matchMedia("(pointer: coarse)").matches) || window.innerWidth < 768; }
  // Saved only when a Column-roles server call is about to redraw the table.
  // Restored after that redraw so a bulk edit cannot nudge page scroll. Not a global click hook.
  var specPageY = null;
  function send(name, val) {
    if (name === "bulk_apply" || name === "order_open" || name === "lvl_reset" || name === "lvl_set") {
      specPageY = window.scrollY || window.pageYOffset || 0;
    }
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, val, { priority: "event" });
  }
  function pinSpecPageY() {
    if (specPageY == null) return;
    var se = document.scrollingElement || document.documentElement;
    if (se) se.scrollTop = specPageY;
    document.documentElement.scrollTop = specPageY;
    if (document.body) document.body.scrollTop = specPageY;
    try { window.scrollTo({ top: specPageY, left: 0, behavior: "instant" }); } catch (x) { window.scrollTo(0, specPageY); }
  }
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
      var isCtl = el.matches("button, .btn, .form-group, .shiny-input-container, select, a, input, .ord-grip");   // touch: long-press shows the tip, a tap just acts
      var trig = coarse() ? (isCtl ? "manual" : "click") : "hover focus";
      var opts = { trigger: trig, container: "body", placement: el.getAttribute("data-bs-placement") || "auto", html: false };
      if (el.closest && el.closest("#bulk-bar")) {
        opts.placement = el.getAttribute("data-bs-placement") || "bottom";
        opts.fallbackPlacements = ["bottom", "top", "right", "left"];
        opts.delay = { show: 400, hide: 80 };
      }
      try { el._dtpTip = new bootstrap.Tooltip(el, opts); } catch (e) {}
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
  // touch: one tooltip at a time
  document.addEventListener("show.bs.tooltip", function (e) {
    if (!coarse()) return;
    Array.prototype.forEach.call(document.querySelectorAll(".gtip"), function (el) { if (el !== e.target && el._dtpTip) el._dtpTip.hide(); });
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
  var menuAnchor = null, suppressClick = false, suppressAllUntil = 0;
  function menuEl() { return document.getElementById("node-menu"); }
  function phoneView() { return window.innerWidth <= 767; }
  function useReadabilityFloor() {
    if (phoneView()) return true;
    if (window.innerWidth <= 932) return true; // landscape phones such as 844x390
    if (window.matchMedia && window.matchMedia("(pointer: coarse)").matches) return true;
    return false;
  }
  // Desktop: a large popover anchored at the node (resizable; drag it by its header). Phone: a bottom sheet.
  function placeMenu() {
    var m = menuEl(); if (!m || !m.classList.contains("open") || !menuAnchor) return;
    var a = document.getElementById("node-" + menuAnchor); if (!a) return;
    var r = a.getBoundingClientRect(), vw = window.innerWidth, vh = window.innerHeight;
    m.setAttribute("data-anchor", JSON.stringify({ node: menuAnchor, left: r.left, top: r.top, bottom: r.bottom, right: r.right }));
    if (phoneView()) { m.classList.add("as-sheet"); m.style.left = ""; m.style.top = ""; m.style.width = ""; m.style.height = ""; m.style.maxHeight = ""; return; }
    m.classList.remove("as-sheet");
    var w = m.offsetWidth || Math.min(980, vw - 16);
    if (m.getAttribute("data-moved") === "1") {   // the user dragged it: keep it where they put it, only clamp to the window
      m.style.left = Math.max(0, Math.min(parseFloat(m.style.left) || 0, vw - Math.min(w, vw))) + "px";
      m.style.top = Math.max(0, Math.min(parseFloat(m.style.top) || 0, vh - 60)) + "px"; return;
    }
    var left = Math.max(8, Math.min(r.left, vw - w - 8));
    var sized = m.getAttribute("data-sized") === "1", below = vh - r.bottom - 14, above = r.top - 14, natural;
    if (sized) natural = m.offsetHeight; else { m.style.maxHeight = "none"; natural = m.scrollHeight + 2; }
    var placeBelow = below >= Math.min(natural, 300) || below >= above, avail = Math.max(160, placeBelow ? below : above);
    if (!sized) m.style.maxHeight = avail + "px";
    var h = Math.min(natural, avail), top = placeBelow ? r.bottom + 6 : Math.max(8, r.top - h - 6);
    m.style.left = left + "px"; m.style.top = top + "px";
  }
  function openMenu(nodeEl) {
    var id = nodeEl.getAttribute("data-node"), m = menuEl(); if (!m) return;
    menuAnchor = id; m.setAttribute("data-node", id); m.removeAttribute("data-moved"); m.removeAttribute("data-sized");
    m.style.height = ""; m.style.width = phoneView() ? "" : Math.min(980, window.innerWidth - 16) + "px";
    m.classList.add("open"); m.setAttribute("aria-hidden", "false");
    stopHint();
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
    var t0 = e.touches[0]; lp = { x: t0.clientX, y: t0.clientY, timer: setTimeout(function () { lp = null; suppressClick = true; suppressAllUntil = Date.now() + 700; openMenu(n); setTimeout(function () { suppressClick = false; }, 700); }, 550) };
  }, { passive: true });
  document.addEventListener("touchmove", function (e) { if (!lp) return; var t = e.touches[0]; if (Math.abs(t.clientX - lp.x) > 10 || Math.abs(t.clientY - lp.y) > 10) { clearTimeout(lp.timer); lp = null; } }, { passive: true });
  document.addEventListener("touchend", function () { if (lp) { clearTimeout(lp.timer); lp = null; } }, { passive: true });
  document.addEventListener("click", function (e) {
    var t = e.target;
    // m24/m31: a click that follows a menu drag or resize and lands outside the menu must not close it;
    // a click inside the menu (a variable, Custom, or an action) must still run.
    if (suppressMenuClick && !(t.closest && t.closest("#node-menu"))) { e.stopPropagation(); e.preventDefault(); return; }
    // the tap that ends a long-press must not land on the sheet that just opened under the finger
    if (Date.now() < suppressAllUntil || (suppressClick && t.closest && t.closest(".nbox"))) { e.stopPropagation(); e.preventDefault(); return; }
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
  document.addEventListener("scroll", function (e) {
    placeMenu();
    if (e.target && e.target.classList && e.target.classList.contains("tree-scroll")) updateScrollFade();
  }, true);

  document.addEventListener("shiny:value", function (e) { if (e.name === "node_menu_ui") setTimeout(placeMenu, 30); if (e.name === "tree_html") setTimeout(placeMenu, 30); });
  document.addEventListener("DOMContentLoaded", function () {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler("dtp_menu", function (msg) { if (!msg.open) closeMenu(); });
      Shiny.addCustomMessageHandler("dtp_drawer", function (msg) { setDrawer(!!msg.open); });
    }
  });

  // ---- v1.2.1: glowing hint, menu drag/resize, tree edges scaled by n, draggable nodes ----
  function stopHint() { var h = document.getElementById("node-hint"); if (h) h.classList.remove("pulse"); try { localStorage.setItem("dtp_menu_seen", "1"); } catch (e) {} document.body.classList.add("menu-seen"); }
  document.addEventListener("mouseover", function (e) { if (e.target.closest && e.target.closest("#node-hint")) { var h = document.getElementById("node-hint"); if (h) h.classList.remove("pulse"); } });
  function hintInit() { var h = document.getElementById("node-hint"); var seen = false; try { seen = localStorage.getItem("dtp_menu_seen") === "1"; } catch (e) {} if (h && seen) h.classList.remove("pulse"); }
  // drag the menu by its header
  var mdrag = null, mres = null, suppressMenuClick = false;
  document.addEventListener("pointerdown", function (e) {
    var head = e.target.closest && e.target.closest("#node-menu .menu-head"); if (!head || phoneView() || e.button !== 0) return;
    if (e.target.closest("button")) return;
    var m = menuEl(), r = m.getBoundingClientRect(); mdrag = { x: e.clientX, y: e.clientY, l: r.left, t: r.top, moved: false }; e.preventDefault();
  });
  document.addEventListener("pointermove", function (e) {
    if (!mdrag) return; var m = menuEl();
    if (Math.abs(e.clientX - mdrag.x) >= 3 || Math.abs(e.clientY - mdrag.y) >= 3) mdrag.moved = true;
    m.style.left = (mdrag.l + e.clientX - mdrag.x) + "px"; m.style.top = Math.max(0, mdrag.t + e.clientY - mdrag.y) + "px"; m.setAttribute("data-moved", "1");
  });
  document.addEventListener("pointerdown", function (e) {
    var g = e.target.closest && e.target.closest("#node-menu .menu-resize"); if (!g || phoneView()) return;
    var m = menuEl(); mres = { x: e.clientX, y: e.clientY, w: m.offsetWidth, h: m.offsetHeight, moved: false }; e.preventDefault(); e.stopPropagation();
  }, true);
  document.addEventListener("pointermove", function (e) {
    if (!mres) return; var m = menuEl();
    if (Math.abs(e.clientX - mres.x) >= 3 || Math.abs(e.clientY - mres.y) >= 3) mres.moved = true;
    m.style.width = Math.max(360, mres.w + e.clientX - mres.x) + "px"; m.style.height = Math.max(200, mres.h + e.clientY - mres.y) + "px"; m.style.maxHeight = "none"; m.setAttribute("data-sized", "1");
  });
  document.addEventListener("pointerup", function () {
    if ((mdrag && mdrag.moved) || (mres && mres.moved)) { suppressMenuClick = true; setTimeout(function () { suppressMenuClick = false; }, 500); }
    mdrag = null; mres = null;
  });
  // node offsets from dragging (screen layout only; kept across re-renders by node id)
  var offsets = {};
  function sendProjectOffsets() { if (window.Shiny) Shiny.setInputValue("tree_offsets", offsets, {priority: "event"}); }
  document.addEventListener("DOMContentLoaded", function () { if (window.Shiny) Shiny.addCustomMessageHandler("dtp_project_offsets", function (value) { offsets = value || {}; relayout(); sendProjectOffsets(); }); });
  function parentNodeId(box, root) {
    if (!box) return "";
    var id = box.getAttribute("data-node") || "";
    if (id === "1") return "";
    var dp = box.getAttribute("data-parent");
    if (dp) return dp;
    var tk = box.closest && box.closest(".tkids");
    if (tk && tk.parentElement) {
      var pb = tk.parentElement.querySelector(":scope > .nbox[data-node]");
      if (pb) return pb.getAttribute("data-node") || "";
    }
    var B = Number((root && root.getAttribute("data-branch-base")) || 2) || 2;
    return String(Math.floor(Number(id) / B));
  }
  function isBelow(d, id) {
    d = String(d); id = String(id);
    if (d === id) return true;
    var root = document.querySelector(".tree-root");
    var seen = 0, cur = d;
    while (cur && cur !== "1" && seen < 64) {
      seen++;
      var box = root && root.querySelector('.nbox[data-node="' + cur + '"]');
      var pid = box ? parentNodeId(box, root) : String(Math.floor(Number(cur) / (Number((root && root.getAttribute("data-branch-base")) || 2) || 2)));
      if (!pid || pid === cur) break;
      if (pid === id) return true;
      cur = pid;
    }
    return false;
  }
  function applyOffsets() {
    Array.prototype.forEach.call(document.querySelectorAll(".tree-root .nbox[data-node]"), function (b) {
      var o = offsets[b.getAttribute("data-node")]; b.style.transform = o ? "translate(" + o.dx + "px," + o.dy + "px)" : ""; b.classList.toggle("moved", !!o);
    });
  }
  function drawEdges() {
    var root = document.querySelector(".tree-root"); if (!root) return;
    root.classList.add("svg-edges");
    var NS = "http://www.w3.org/2000/svg";
    var svg = root.querySelector("svg.tree-edges");
    if (!svg) { svg = document.createElementNS(NS, "svg"); svg.setAttribute("class", "tree-edges"); svg.setAttribute("aria-hidden", "true"); root.insertBefore(svg, root.firstChild); }
    var rr = root.getBoundingClientRect(), boxes = {}, nroot = 0, k = fitScale || 1;
    Array.prototype.forEach.call(root.querySelectorAll(".nbox[data-node]"), function (b) { boxes[b.getAttribute("data-node")] = b; });
    if (boxes["1"]) nroot = Number(boxes["1"].getAttribute("data-n")) || 1;
    var maxW = Math.max(1, root.scrollWidth), maxH = Math.max(1, root.scrollHeight);
    var frag = document.createDocumentFragment();
    Object.keys(boxes).forEach(function (id) {
      if (id === "1") return;
      var c = boxes[id], pid = parentNodeId(c, root), p = boxes[pid];
      if (!p) return;
      var pr = p.getBoundingClientRect(), cr = c.getBoundingClientRect(), n = Number(c.getAttribute("data-n")) || 0;
      var x1 = (pr.left + pr.width / 2 - rr.left) / k, y1 = (pr.bottom - rr.top) / k;
      var x2 = (cr.left + cr.width / 2 - rr.left) / k, y2 = (cr.top - rr.top) / k;
      var my = (y1 + y2) / 2;
      maxW = Math.max(maxW, Math.ceil(Math.max(x1, x2) + 24));
      maxH = Math.max(maxH, Math.ceil(Math.max(y1, y2) + 24));
      var ratio = nroot > 0 ? Math.max(0, Math.min(1, n / nroot)) : 0;
      var w = Math.max(1.5, 16 * ratio);
      var path = document.createElementNS(NS, "path");
      path.setAttribute("class", "edge");
      path.setAttribute("data-parent", pid);
      path.setAttribute("data-child", id);
      path.setAttribute("data-n", String(n));
      path.setAttribute("stroke-width", w.toFixed(2));
      path.setAttribute("d", "M" + x1.toFixed(1) + "," + y1.toFixed(1) + " C" + x1.toFixed(1) + "," + my.toFixed(1) + " " + x2.toFixed(1) + "," + my.toFixed(1) + " " + x2.toFixed(1) + "," + y2.toFixed(1));
      var title = document.createElementNS(NS, "title");
      title.textContent = "Branch to node " + id + ": n = " + n.toLocaleString("en-US") + " (" + (100 * ratio).toFixed(1) + "% of Training)";
      path.appendChild(title);
      frag.appendChild(path);
    });
    svg.setAttribute("width", String(maxW));
    svg.setAttribute("height", String(maxH));
    svg.setAttribute("viewBox", "0 0 " + maxW + " " + maxH);
    svg.style.width = maxW + "px";
    svg.style.height = maxH + "px";
    while (svg.firstChild) svg.removeChild(svg.firstChild);
    svg.appendChild(frag);
  }
  // Fit tree: scale the picture to the box width. Auto: on when a shrink to 60% or more is enough; the button toggles it.
  // On a phone, default Fit keeps every node number and label at least 11 px and lets you pan the rest.
  // On a desktop, Fit always shows the whole tree (the readability floor does not apply).
  var fitScale = 1, fitMode = "auto";
  function smallestNodeFont(root) {
    var min = Infinity, els = root.querySelectorAll(".nlab, .nbox, .ntab, .ntab td, .nother, .nstat, .nedge, .badge-small, .nbox td, .nbox th, .nbox span, .nbox div");
    for (var i = 0; i < els.length; i++) {
      var t = (els[i].textContent || "").trim();
      if (!t) continue;
      var fs = parseFloat(window.getComputedStyle(els[i]).fontSize);
      if (fs > 0 && fs < min) min = fs;
    }
    return isFinite(min) ? min : 12;
  }
  function contentSize(box) {
    var cs = window.getComputedStyle(box);
    var padX = (parseFloat(cs.paddingLeft) || 0) + (parseFloat(cs.paddingRight) || 0);
    var padY = (parseFloat(cs.paddingTop) || 0) + (parseFloat(cs.paddingBottom) || 0);
    return { w: Math.max(1, box.clientWidth - padX), h: Math.max(1, box.clientHeight - padY) };
  }
  function treeNaturalSize(root, box) {
    var prevMin = root.style.minWidth, prevWidth = root.style.width;
    root.style.transform = "none";
    root.classList.remove("fit");
    root.style.marginRight = "0px";
    root.style.marginBottom = "0px";
    root.style.minWidth = "0px";
    root.style.width = "auto";
    box.style.height = "";
    box.classList.remove("fitted");
    void root.offsetWidth;
    var origin = root.getBoundingClientRect();
    var nodes = root.querySelectorAll(".nbox[data-node]");
    var i, r, maxR = 0, maxB = 0;
    for (i = 0; i < nodes.length; i++) {
      r = nodes[i].getBoundingClientRect();
      maxR = Math.max(maxR, r.right - origin.left);
      maxB = Math.max(maxB, r.bottom - origin.top);
    }
    var boxW = Math.ceil(maxR + 0.5), boxH = Math.ceil(maxB + 0.5);
    // Prefer the painted node extent. A leftover min-width can inflate scrollWidth
    // (for example after a 1920 to 1024 shrink) and over-shrink on the next Fit.
    var need = root.scrollWidth, needH = root.scrollHeight;
    var w = boxW, h = Math.max(needH, boxH);
    if (need > 0 && need <= boxW * 1.08) w = Math.max(need, boxW);
    root.style.minWidth = prevMin;
    root.style.width = prevWidth;
    void root.offsetWidth;
    return { w: Math.max(1, w), h: Math.max(1, h) };
  }
  function applyFit() {
    var root = document.querySelector(".tree-root"), box = document.querySelector(".tree-scroll"); if (!root || !box) return;
    var nat = treeNaturalSize(root, box);
    var haveBox = contentSize(box);
    var need = nat.w, needH = nat.h, have = haveBox.w;
    fitScale = 1;
    root.classList.remove("fit");
    root.style.transform = "";
    root.style.marginRight = "";
    root.style.marginBottom = "";
    root.style.minWidth = "";
    box.classList.remove("fitted");
    if (!have || !need) { updatePanHint(); return; }
    var k = Math.min(1, have / need);
    // v2.2.2 AT50: in the full-screen workspace the canvas height is fixed, so fit the height as well as the width.
    if (document.body.classList.contains("tree-fs") && needH > 0 && haveBox.h > 0) k = Math.min(k, haveBox.h / needH);
    if (k < 1 && need * k > have) k = have / need;
    var mode = (fitMode === "auto" && phoneView()) ? "on" : fitMode;
    // Default auto: if the tree no longer fits, fit it. Explicit off stays unscaled and scrollable.
    var on = mode === "on" || (mode === "auto" && k < 1);
    var minK = 0.6;
    if (useReadabilityFloor()) minK = Math.max(0.6, 11 / (smallestNodeFont(root) || 12));
    if (on && k < 1) {
      var use = Math.max(k, minK);
      // Do not overshoot the box unless the readability floor requires it (then the box scrolls).
      if (need * use > have && use > minK + 1e-6) use = Math.max(minK, Math.floor((have / need) * 10000) / 10000);
      fitScale = use;
      root.classList.add("fit");
      root.style.transform = "scale(" + Number(fitScale).toFixed(4) + ")";
      root.style.marginRight = Math.min(0, need * fitScale - need) + "px";
      root.style.marginBottom = Math.min(0, needH * fitScale - needH) + "px";
      if (!document.body.classList.contains("tree-fs")) box.style.height = Math.ceil(needH * fitScale + 16) + "px";
    } else {
      root.style.minWidth = need + "px";
      box.style.height = "";
    }
    var visualW = need * fitScale, visualH = needH * fitScale;
    var fullyInW = visualW <= have + 0.5;
    var fullyInH = visualH <= haveBox.h + 0.5;
    box.classList.toggle("fitted", fitScale < 1 && fullyInW && fullyInH);
    if (fullyInW) box.scrollLeft = 0;
    if (!fullyInW && box.scrollLeft === 0) {
      var n1 = document.getElementById("node-1");
      if (n1) { var br = box.getBoundingClientRect(), nr = n1.getBoundingClientRect(); box.scrollLeft = Math.max(0, nr.left + nr.width / 2 - br.left - have / 2); }
    }
    var bt = document.getElementById("btn_fit_tree"); if (bt) { bt.setAttribute("aria-pressed", fitScale < 1 ? "true" : "false"); bt.classList.toggle("active", fitScale < 1); }
    updatePanHint();
  }

  function updatePanHint() {
    var box = document.querySelector(".tree-scroll"); if (!box) return;
    var hint = document.getElementById("tree-pan-hint");
    if (!hint) {
      hint = document.createElement("div");
      hint.id = "tree-pan-hint";
      hint.className = "tree-pan-hint";
      hint.setAttribute("role", "note");
      hint.textContent = "Swipe sideways to see more";
      var tools = document.querySelector(".tree-tools");
      if (tools && tools.parentNode) tools.parentNode.insertBefore(hint, box);
      else if (box.parentNode) box.parentNode.insertBefore(hint, box);
    }
    var root = document.querySelector(".tree-root");
    var visualW = root ? root.getBoundingClientRect().width : 0;
    var cs = window.getComputedStyle(box);
    var contentW = box.clientWidth - (parseFloat(cs.paddingLeft) || 0) - (parseFloat(cs.paddingRight) || 0);
    var show = visualW > contentW + 2;
    // Phone / touch: swipe. Desktop (v1.4): the tree is at the smallest readable size (0.6) and still wider than the box, so say how to see the rest.
    var touch = phoneView() || (window.matchMedia && window.matchMedia("(pointer: coarse)").matches);
    var txt = touch ? "Swipe sideways to see more" : ("Wide tree: scroll sideways to see every node" + (fitScale < 1 ? " (shown at the smallest readable size)" : ""));
    if (hint.textContent !== txt) hint.textContent = txt;
    hint.classList.toggle("desktop", !touch);
    if (show) hint.removeAttribute("hidden"); else hint.setAttribute("hidden", "");
    hint.classList.toggle("show", show);
  }
  // On a phone, a drag must not pull the grabbed node further off the visible tree area.
  // Only that node is constrained: shifting a whole subtree to fit every descendant would yank it off-screen.
  // Overflow already present at pointer-down is kept (a child in a wide tree may start partly out of view).
  // After Fit tree runs at the end of the drag, the same rule is applied again so a scale change cannot
  // leave the node clipped off-canvas.
  var lastClamp = null;
  function boxOverflow(r, br, pad) {
    return { L: br.left + pad - r.left, R: r.right - (br.right - pad), T: br.top + pad - r.top, B: r.bottom - (br.bottom - pad) };
  }
  function clampPhoneDrag(job) {
    if (!phoneView() || !job) return false;
    var box = document.querySelector(".tree-scroll"); if (!box) return false;
    var el = document.querySelector('.tree-root .nbox[data-node="' + job.id + '"]'); if (!el) return false;
    var br = box.getBoundingClientRect(), r = el.getBoundingClientRect(), k = fitScale || 1, pad = 4, dx = 0, dy = 0;
    var ov = boxOverflow(r, br, pad), ov0 = job.ov || { L: 0, R: 0, T: 0, B: 0 };
    function cap(cur, start) { start = Math.max(0, start || 0); return cur > start ? cur - start : 0; }
    if (r.width < br.width - 2 * pad) {
      var exL = cap(ov.L, ov0.L), exR = cap(ov.R, ov0.R);
      dx = exL ? exL : (exR ? -exR : 0);
    } else {
      var exLw = cap(ov.L, ov0.L); if (exLw) dx = exLw;
    }
    if (r.height < br.height - 2 * pad) {
      var exT = cap(ov.T, ov0.T), exB = cap(ov.B, ov0.B);
      dy = exT ? exT : (exB ? -exB : 0);
    } else {
      var exTw = cap(ov.T, ov0.T); if (exTw) dy = exTw;
    }
    if (!dx && !dy) return false;
    Array.prototype.forEach.call(document.querySelectorAll(".tree-root .nbox[data-node]"), function (b) {
      var id = b.getAttribute("data-node"); if (!isBelow(id, job.id)) return;
      if (!offsets[id]) offsets[id] = { dx: 0, dy: 0 };
      offsets[id].dx += dx / k; offsets[id].dy += dy / k;
    });
    return true;
  }
  // After a phone drag, do not leave a 1 px sliver (or box-shadow) of a neighbour at the scroll edge:
  // it reads as an empty box. Nudge the scroll to hide it, without pushing the grabbed node out of view.
  function hidePhoneSlivers(grabId) {
    if (!phoneView()) return false;
    var box = document.querySelector(".tree-scroll"); if (!box) return false;
    var br = box.getBoundingClientRect(), shift = 0, edge = 12;
    Array.prototype.forEach.call(box.querySelectorAll(".tree-root .nbox[data-node]"), function (el) {
      var r = el.getBoundingClientRect();
      if (r.left < br.left && r.right < br.left + edge && r.right > br.left - edge) {
        shift = Math.max(shift, Math.ceil(r.right - br.left + edge));
      } else if (r.right > br.right && r.left > br.right - edge && r.left < br.right + edge) {
        var s = Math.floor(r.left - br.right - edge);
        if (shift === 0 || s < 0) shift = shift > 0 ? shift : s;
      }
    });
    if (!shift) return false;
    if (grabId) {
      var g = document.querySelector('.tree-root .nbox[data-node="' + grabId + '"]');
      if (g) {
        var r = g.getBoundingClientRect();
        if (shift > 0 && r.left - shift < br.left + 1) shift = Math.max(0, Math.floor(r.left - (br.left + 1)));
        if (shift < 0 && r.right - shift > br.right - 1) shift = Math.min(0, Math.ceil(r.right - (br.right - 1)));
      }
    }
    if (!shift) return false;
    box.scrollLeft += shift;
    return true;
  }
  function updateScrollFade() {
    var box = document.querySelector(".tree-scroll"); if (!box) return;
    box.classList.toggle("fade-left", box.scrollLeft > 1);
    box.classList.toggle("fade-right", box.scrollLeft + box.clientWidth < box.scrollWidth - 1);
  }
  function relayout() {
    applyOffsets();
    if (!ndrag) applyFit();
    var job = ndrag ? { id: ndrag.id, ov: ndrag.ov } : lastClamp;
    if (phoneView() && clampPhoneDrag(job)) applyOffsets();
    if (phoneView() && !ndrag) hidePhoneSlivers(job && job.id);
    updateScrollFade();
    drawEdges(); if (menuAnchor) placeMenu();
  }
  document.addEventListener("click", function (e) { if (e.target.closest && e.target.closest("#btn_fit_tree")) { fitMode = fitScale < 1 ? "off" : "on"; relayout(); } });
  window.DTP_LAYOUT = { offsets: function () { return offsets; }, redraw: relayout, scale: function () { return fitScale; } };
  var ndrag = null, DRAG_PX = 6;
  document.addEventListener("pointerdown", function (e) {
    var b = e.target.closest && e.target.closest(".tree-root .nbox[data-node]"); if (!b) return;
    var grip = e.target.closest(".ndrag");
    if (e.pointerType === "mouse" ? e.button !== 0 : !grip) return;   // mouse: anywhere on the node; touch/pen: the grip only (the rest scrolls)
    ndrag = { id: b.getAttribute("data-node"), x: e.clientX, y: e.clientY, moved: false, pid: e.pointerId, start: {}, ov: { L: 0, R: 0, T: 0, B: 0 } };
    Object.keys(offsets).forEach(function (k) { ndrag.start[k] = { dx: offsets[k].dx, dy: offsets[k].dy }; });
    if (phoneView()) {
      var box0 = document.querySelector(".tree-scroll");
      if (box0) ndrag.ov = boxOverflow(b.getBoundingClientRect(), box0.getBoundingClientRect(), 4);
    }
    if (grip) e.preventDefault();
  });
  document.addEventListener("pointermove", function (e) {
    if (!ndrag || e.pointerId !== ndrag.pid) return;
    var dx = e.clientX - ndrag.x, dy = e.clientY - ndrag.y;
    if (!ndrag.moved && Math.abs(dx) < DRAG_PX && Math.abs(dy) < DRAG_PX) return;
    if (!ndrag.moved) { ndrag.moved = true; document.body.classList.add("node-dragging"); if (lp) { clearTimeout(lp.timer); lp = null; } }
    Array.prototype.forEach.call(document.querySelectorAll(".tree-root .nbox[data-node]"), function (b) {
      var id = b.getAttribute("data-node"); if (!isBelow(id, ndrag.id)) return;
      var s0 = ndrag.start[id] || { dx: 0, dy: 0 }; offsets[id] = { dx: s0.dx + dx / (fitScale || 1), dy: s0.dy + dy / (fitScale || 1) };
    });
    relayout(); e.preventDefault();
  });
  function endDrag() {
    if (!ndrag) return;
    var moved = ndrag.moved;
    if (moved) lastClamp = { id: ndrag.id, ov: ndrag.ov };
    ndrag = null; document.body.classList.remove("node-dragging");
    if (moved) {
      relayout();
      sendProjectOffsets();
      lastClamp = null;
      suppressClick = true; setTimeout(function () { suppressClick = false; }, 350);
    }
  }
  document.addEventListener("pointerup", endDrag); document.addEventListener("pointercancel", endDrag);
  document.addEventListener("contextmenu", function (e) { if (suppressClick && e.target.closest && e.target.closest(".nbox")) { e.preventDefault(); e.stopImmediatePropagation(); } }, true);
  document.addEventListener("click", function (e) { if (e.target.closest && e.target.closest("#btn_reset_layout")) { offsets = {}; relayout(); sendProjectOffsets(); } });
  document.addEventListener("shiny:value", function (e) { if (e.name === "tree_html") { requestAnimationFrame(relayout); setTimeout(relayout, 60); } });
  var fitResizeTimer = null;
  window.addEventListener("resize", function () {
    clearTimeout(fitResizeTimer);
    fitResizeTimer = setTimeout(relayout, 120);
  });
  document.addEventListener("shown.bs.tab", function () { setTimeout(relayout, 80); hideTips(); });
  // A tooltip left open on a control of the previous tab would otherwise stay stuck on screen.
  function hideTips() {
    Array.prototype.forEach.call(document.querySelectorAll("[aria-describedby^='tooltip']"), function (el) {
      var t = window.bootstrap && bootstrap.Tooltip && bootstrap.Tooltip.getInstance(el); if (t) t.hide();
    });
    Array.prototype.forEach.call(document.querySelectorAll(".tooltip"), function (t) { t.remove(); });
  }
  document.addEventListener("DOMContentLoaded", hintInit);
  // redraw the branch lines whenever the tree is re-rendered
  document.addEventListener("DOMContentLoaded", function () {
    var t = document.getElementById("tree_html"); if (!t || !window.MutationObserver) return; var q = false;
    new MutationObserver(function (recs) { if (q) return; if (recs.every(function (r) { return r.target.closest && r.target.closest("svg.tree-edges"); })) return; q = true; requestAnimationFrame(function () { q = false; relayout(); }); }).observe(t, { childList: true, subtree: true });
  });
  // re-place the menu whenever its content changes (Shiny fills it after the open)
  document.addEventListener("DOMContentLoaded", function () {
    var m = menuEl(); if (!m || !window.MutationObserver) return; var queued = false;
    new MutationObserver(function () { if (queued) return; queued = true; requestAnimationFrame(function () { queued = false; placeMenu(); }); }).observe(m, { childList: true, subtree: true });
  });
  var pending = false;
  var mo = new MutationObserver(function () { if (pending) return; pending = true; setTimeout(function () { pending = false; initTips(document); }, 150); });
  document.addEventListener("DOMContentLoaded", function () { initTips(document); mo.observe(document.body, { childList: true, subtree: true }); });

  // ---- v1.3 (AT26) bulk edits in the Column roles table: row checks, select all / none, shift-click ranges ----
  var bulkSel = [], lastCheck = null, specScroll = 0;
  function specChecks() { return Array.prototype.slice.call(document.querySelectorAll("#spec-table tbody .row-check")); }
  function bulkSync() {
    var cbs = specChecks();
    if (!cbs.length && bulkSel.length) return;   // mid-redraw: keep the selection until the new boxes exist
    var cols = cbs.map(function (c) { return c.getAttribute("data-col"); });
    bulkSel = bulkSel.filter(function (c) { return cols.indexOf(c) >= 0; });
    cbs.forEach(function (c) { var on = bulkSel.indexOf(c.getAttribute("data-col")) >= 0; c.checked = on; var tr = c.closest("tr"); if (tr) tr.classList.toggle("is-selected", on); });
    var all = document.getElementById("spec_check_all");
    if (all) { all.checked = cbs.length > 0 && bulkSel.length === cbs.length; all.indeterminate = bulkSel.length > 0 && bulkSel.length < cbs.length; }
    var cnt = document.getElementById("bulk-count"); if (cnt) { cnt.querySelector("b").textContent = bulkSel.length; cnt.classList.toggle("has-sel", bulkSel.length > 0); }
    var bar = document.getElementById("bulk-bar"); if (bar) bar.classList.toggle("active", bulkSel.length > 0);
    Array.prototype.forEach.call(document.querySelectorAll(".bulk-go"), function (b) { b.disabled = bulkSel.length === 0; });
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("spec_sel", bulkSel.slice());
  }
  function bulkSet(col, on) { var i = bulkSel.indexOf(col); if (on && i < 0) bulkSel.push(col); if (!on && i >= 0) bulkSel.splice(i, 1); }
  document.addEventListener("click", function (e) {
    var t = e.target; if (!t.closest) return;
    var cb = t.closest(".row-check");
    if (!cb) { var td = t.closest("#spec-table td.sel-cell"); if (td) { cb = td.querySelector(".row-check"); if (cb) { cb.checked = !cb.checked; } } }
    if (cb) {
      var cbs = specChecks(), idx = cbs.indexOf(cb), on = cb.checked;
      if (e.shiftKey && lastCheck !== null && lastCheck < cbs.length) { var a = Math.min(lastCheck, idx), b = Math.max(lastCheck, idx); for (var k = a; k <= b; k++) bulkSet(cbs[k].getAttribute("data-col"), on); }
      else bulkSet(cb.getAttribute("data-col"), on);
      lastCheck = idx; bulkSync(); return;
    }
    if (t.closest("#spec_check_all")) { var on2 = t.closest("#spec_check_all").checked; bulkSel = on2 ? specChecks().map(function (c) { return c.getAttribute("data-col"); }) : []; lastCheck = null; bulkSync(); return; }
    if (t.closest("#bulk_all")) { bulkSel = specChecks().map(function (c) { return c.getAttribute("data-col"); }); bulkSync(); return; }
    if (t.closest("#bulk_none")) { bulkSel = []; lastCheck = null; bulkSync(); return; }
    var go = t.closest("#bulk_role_btn, #bulk_type_btn");
    if (go) { var field = go.id === "bulk_type_btn" ? "type" : "role"; var sel = document.querySelector(field === "type" ? ".bulk-type" : ".bulk-role");
      send("bulk_apply", { field: field, value: sel ? sel.value : "", cols: bulkSel.slice(), nonce: Math.random() }); return; }
    // ---- AT28 inline ordinal order ----
    var oo = t.closest(".ord-open"); if (oo) { send("order_open", { col: oo.getAttribute("data-col"), nonce: Math.random() }); return; }
    var rs = t.closest(".lvl-reset"); if (rs) { send("lvl_reset", { col: rs.getAttribute("data-col"), nonce: Math.random() }); return; }
  });
  function watchSpecTable() {
    var host = document.getElementById("spec_table");
    if (!host || host.getAttribute("data-dtp-obs") === "1") return;
    host.setAttribute("data-dtp-obs", "1");
    new MutationObserver(function () { bulkSync(); }).observe(host, { childList: true, subtree: true });
  }
  document.addEventListener("shiny:value", function (e) {
    if (e.name !== "spec_table") return;
    var w = document.querySelector("#spec_table .spec-wrap"); specScroll = w ? w.scrollTop : 0;
    watchSpecTable();
    var tries = 0;
    (function retry() {
      var w2 = document.querySelector("#spec_table .spec-wrap"); if (w2) w2.scrollTop = specScroll;
      bulkSync();
      pinSpecPageY();
      if (!specChecks().length && tries++ < 25) { setTimeout(retry, 40); return; }
      var ed = document.getElementById("order-editor");
      if (ed && w2) { var r = ed.getBoundingClientRect(), b = w2.getBoundingClientRect(); if (r.bottom > b.bottom || r.top < b.top) w2.scrollTop += (r.top - b.top) - 60; }
      pinSpecPageY();
      if (specPageY != null) {
        setTimeout(pinSpecPageY, 0);
        setTimeout(pinSpecPageY, 50);
        setTimeout(function () { pinSpecPageY(); specPageY = null; }, 200);
      }
    })();
  });
  document.addEventListener("DOMContentLoaded", watchSpecTable);
  // Drag-and-drop reordering of ordinal levels (pointer events: mouse, pen and touch).
  var odrag = null;
  document.addEventListener("pointerdown", function (e) {
    var it = e.target.closest && e.target.closest(".order-editor .ord-item"); if (!it || e.target.closest("button")) return;
    if (e.pointerType === "mouse" && e.button !== 0) return;
    var list = it.parentElement; e.preventDefault();
    odrag = { it: it, list: list, y0: e.clientY, id: e.pointerId, moved: false };
    try { it.setPointerCapture(e.pointerId); } catch (x) {}
    it.classList.add("dragging"); list.classList.add("sorting");
  });
  document.addEventListener("pointermove", function (e) {
    if (!odrag || e.pointerId !== odrag.id) return;
    var it = odrag.it, list = odrag.list, dy = e.clientY - odrag.y0; if (Math.abs(dy) > 3) odrag.moved = true;
    it.style.transform = "translateY(" + dy + "px)";
    var sibs = Array.prototype.slice.call(list.children).filter(function (x) { return x !== it; });
    var before = null;
    for (var i = 0; i < sibs.length; i++) { var r = sibs[i].getBoundingClientRect(); if (e.clientY < r.top + r.height / 2) { before = sibs[i]; break; } }
    var rect0 = it.getBoundingClientRect();
    if (before !== it.nextElementSibling || (before === null && it !== list.lastElementChild)) {
      list.insertBefore(it, before);
      var rect1 = it.getBoundingClientRect(); odrag.y0 += (rect1.top - rect0.top); it.style.transform = "translateY(" + (e.clientY - odrag.y0) + "px)";
      Array.prototype.forEach.call(list.children, function (x, k) { var rk = x.querySelector(".ord-rank"); if (rk) rk.textContent = k + 1; });
    }
  });
  function endOrderDrag(e) {
    if (!odrag || (e && e.pointerId !== odrag.id)) return;
    var d = odrag; odrag = null; d.it.style.transform = ""; d.it.classList.remove("dragging"); d.list.classList.remove("sorting");
    var ed = d.list.closest(".order-editor"); var order = Array.prototype.map.call(d.list.children, function (x) { return x.getAttribute("data-level"); });
    if (d.moved && ed) send("lvl_set", { col: ed.getAttribute("data-col"), order: order, nonce: Math.random() });
  }
  document.addEventListener("pointerup", endOrderDrag); document.addEventListener("pointercancel", endOrderDrag);
  window.DTP_ORDER = { send: function (col, order) { send("lvl_set", { col: col, order: order, nonce: Math.random() }); } };

  // ---- v1.3 (AT27) R Code tab: copy the whole script (the engine block included) ----
  function rcodeText() { return Array.prototype.map.call(document.querySelectorAll("#rcode_box code"), function (c) { return c.textContent; }).join(""); }
  window.DTP_RCODE = { text: rcodeText };
  document.addEventListener("click", function (e) {
    if (!(e.target.closest && e.target.closest("#rc_copy"))) return;
    var txt = rcodeText(), st = document.getElementById("rc_copied"), n = txt ? txt.split("\n").length - 1 : 0;
    function done(ok) { window.DTP_LAST_COPY = { ok: ok, chars: txt.length, lines: n }; if (st) { st.textContent = ok ? ("Copied " + n.toLocaleString() + " lines") : "Copy failed: use Download .R"; st.classList.add("show"); setTimeout(function () { st.classList.remove("show"); }, 2600); } }
    function fallback() { var ta = document.createElement("textarea"); ta.value = txt; ta.setAttribute("readonly", ""); ta.style.position = "fixed"; ta.style.opacity = "0"; document.body.appendChild(ta); ta.select(); var ok = false; try { ok = document.execCommand("copy"); } catch (x) {} document.body.removeChild(ta); done(ok); }
    if (!txt) { done(false); return; }
    if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(txt).then(function () { done(true); }, fallback); else fallback();
  });

  // ---- v1.3 (AT29) step navigation progress: a tick on each finished step and a progress bar ----
  var STEPS = ["data", "eda", "partition", "tree", "report", "model", "score", "hier", "indirect", "predictive", "whatif", "causal", "othermethods", "autodash", "ai_studio", "ai_summary", "rcode"];
  // ---- v2.2 (AT46) AI Summary: one-click copy executive summary ----
  document.addEventListener("click", function (e) {
    var btn = e.target.closest && e.target.closest("#ais_copy");
    if (!btn) return;
    var ta = document.getElementById("ais_raw_md");
    var txt = ta ? ta.value : "";
    function done(ok) {
      window.DTP_AIS_LAST_COPY = { ok: ok, chars: txt.length };
      var orig = btn.getAttribute("data-orig") || btn.textContent;
      btn.setAttribute("data-orig", orig);
      btn.textContent = ok ? "Copied!" : "Copy failed";
      setTimeout(function () { btn.textContent = orig; }, 2200);
    }
    function fallback() {
      var el = document.createElement("textarea"); el.value = txt; el.setAttribute("readonly", ""); el.style.position = "fixed"; el.style.opacity = "0";
      document.body.appendChild(el); el.select(); var ok = false; try { ok = document.execCommand("copy"); } catch (x) {} document.body.removeChild(el); done(ok);
    }
    if (!txt) { done(false); return; }
    if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(txt).then(function () { done(true); }, fallback); else fallback();
  });
   // workflow order (AT38); the same order as TAB_ORDER in R/ui_main.R, minus "help"; a test compares them
  window.DTP_STEPS = STEPS;
  function setProgress(done) {
    var k = 0;
    STEPS.forEach(function (s) { var a = document.querySelector('.navbar a[data-value="' + s + '"]'); var on = !!(done && done[s]); if (on) k++; if (a) { a.classList.toggle("step-done", on); a.setAttribute("data-done", on ? "true" : "false"); } var sb = document.querySelector('#studio-sidebar .sb-item[data-tab="' + s + '"]'); if (sb) { sb.classList.toggle("step-done", on); sb.setAttribute("data-done", on ? "true" : "false"); } });
    var p = document.getElementById("step-progress"); if (!p) return;
    p.querySelector(".sp-text").textContent = k + " of " + STEPS.length + " steps done"; p.querySelector(".sp-fill").style.width = Math.round(100 * k / STEPS.length) + "%"; p.setAttribute("data-done", k);
  }
  document.addEventListener("DOMContentLoaded", function () {
    if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler("dtp_progress", function (msg) { setProgress(msg.done); });
  });
  // scroll a card into view after a long computation finishes (Auto dashboard)
  document.addEventListener("DOMContentLoaded", function () {
    if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler("dtp_scrollto", function (m) { var el = document.querySelector(m.sel); if (el) setTimeout(function () { try { window.scrollTo({ top: el.getBoundingClientRect().top + window.scrollY - 64, behavior: "auto" }); } catch (x) { el.scrollIntoView(); } }, 300); });
  });
  // Auto dashboard: tell the server how wide the dashboard card is, so the plots are sized to fit (phone, laptop, desktop)
  (function () {
    function adWidth() { var c = document.querySelector(".gcard[data-gloss=ad_dashboard] .card-body"); if (c && c.clientWidth > 0 && window.Shiny && Shiny.setInputValue) Shiny.setInputValue("ad_width", Math.round(c.clientWidth)); }
    document.addEventListener("shown.bs.tab", adWidth); window.addEventListener("resize", adWidth); document.addEventListener("shiny:connected", adWidth);
    document.addEventListener("click", function (e) { if (e.target && e.target.closest && e.target.closest("#ad_generate")) adWidth(); }, true);
  })();
  // keep the active step in view in the horizontally scrolling step bar (phones, narrow laptops)
  document.addEventListener("shown.bs.tab", function (e) { var a = e.target; if (a && a.closest && a.closest(".navbar")) { try { a.scrollIntoView({ block: "nearest", inline: "center", behavior: "smooth" }); } catch (x) {} window.scrollTo({ top: 0 }); markStepOverflow(); setTimeout(function () { try { a.scrollIntoView({ block: "nearest", inline: "center", behavior: "auto" }); } catch (x) {} markStepOverflow(); }, 350); } });
  function ensureStepHints() {
    var nav = document.querySelector(".navbar"); if (!nav) return;
    function hint(side) {
      var id = "step-more-" + side, el = document.getElementById(id);
      if (el) return el;
      el = document.createElement("button");
      el.id = id; el.type = "button"; el.className = "step-more-hint " + side;
      el.setAttribute("aria-label", side === "right" ? "More steps" : "Previous steps");
      el.setAttribute("data-gloss", "step_more");
      el.setAttribute("data-bs-title", (window.DTP_GLOSS && window.DTP_GLOSS.step_more) || "More steps sit off to the side of this bar. Scroll sideways, or use this control, to reach them.");
      el.classList.add("gtip");
      el.innerHTML = side === "right"
        ? '<svg viewBox="0 0 16 16" fill="currentColor" aria-hidden="true"><path d="M5.2 2.3a.75.75 0 0 1 1.06 0l5.2 5.2a.75.75 0 0 1 0 1.06l-5.2 5.2a.75.75 0 1 1-1.06-1.06L9.84 8 5.2 3.36a.75.75 0 0 1 0-1.06z"/></svg>'
        : '<svg viewBox="0 0 16 16" fill="currentColor" aria-hidden="true"><path d="M10.8 2.3a.75.75 0 0 1 0 1.06L6.16 8l4.64 4.64a.75.75 0 1 1-1.06 1.06l-5.2-5.2a.75.75 0 0 1 0-1.06l5.2-5.2a.75.75 0 0 1 1.06 0z"/></svg>';
      el.addEventListener("click", function () {
        var ul = document.querySelector(".navbar .navbar-nav"); if (!ul) return;
        ul.scrollBy({ left: side === "right" ? Math.max(80, ul.clientWidth * 0.7) : -Math.max(80, ul.clientWidth * 0.7), behavior: "smooth" });
      });
      nav.appendChild(el);
      return el;
    }
    hint("left"); hint("right");
    initTips(nav);
  }
  function stepHostPad(host, moreL, moreR) {
    if (!host) return;
    if (!host.hasAttribute("data-dtp-pad")) {
      var cs = window.getComputedStyle(host);
      host.setAttribute("data-dtp-pad", parseFloat(cs.paddingLeft) + "," + parseFloat(cs.paddingRight));
    }
    var base = host.getAttribute("data-dtp-pad").split(",");
    if (!phoneView() || (!moreL && !moreR)) {
      host.style.paddingLeft = "";
      host.style.paddingRight = "";
      return;
    }
    host.style.paddingLeft = ((moreL ? 48 : 0) + parseFloat(base[0])) + "px";
    host.style.paddingRight = ((moreR ? 48 : 0) + parseFloat(base[1])) + "px";
  }
  function markStepOverflow() {
    var ul = document.querySelector(".navbar .navbar-nav"); if (!ul) return;
    var host = ul.parentNode;
    if (!phoneView()) {
      ul.classList.remove("step-more-left", "step-more-right");
      stepHostPad(host, false, false);
      ul.style.paddingLeft = "";
      ul.style.paddingRight = "";
      var hl = document.getElementById("step-more-left"), hr = document.getElementById("step-more-right");
      if (hl) hl.setAttribute("hidden", "");
      if (hr) hr.setAttribute("hidden", "");
      return;
    }
    ensureStepHints();
    // Measure overflow on the full-width row, then reserve a 48 px gutter so the chevrons do not sit on labels.
    stepHostPad(host, false, false);
    var moreL = ul.scrollLeft > 2, moreR = ul.scrollLeft + ul.clientWidth < ul.scrollWidth - 2;
    ul.classList.toggle("step-more-left", moreL);
    ul.classList.toggle("step-more-right", moreR);
    // CSS already reserves the 44 px chevron gutters; do not add a second 48 px inset on the row.
    // Do not reset scrollLeft here: a just-fired scrollIntoView would still be at 0 during a smooth scroll.
    stepHostPad(host, false, false);
    ul.style.paddingRight = "";
    ul.style.paddingLeft = "";
    var l = document.getElementById("step-more-left"), r = document.getElementById("step-more-right");
    if (l) { if (moreL) l.removeAttribute("hidden"); else l.setAttribute("hidden", ""); }
    if (r) { if (moreR) r.removeAttribute("hidden"); else r.setAttribute("hidden", ""); }
  }
  document.addEventListener("DOMContentLoaded", function () {
    var ul = document.querySelector(".navbar .navbar-nav");
    if (ul && !ul.getAttribute("data-dtp-scroll")) {
      ul.setAttribute("data-dtp-scroll", "1");
      ul.addEventListener("scroll", markStepOverflow, { passive: true });
    }
    markStepOverflow();
  });
  window.addEventListener("resize", function () { markStepOverflow(); });

  // Dock success toasts in a reserved status strip under the sticky top bar. Released as soon as the toast is gone.
  // Opening the strip can change scrollY by about the strip height (scroll anchoring). Pin the pre-open Y
  // while the strip is open; a later user or test scroll (beyond that small shift) is left alone.
  var placingToasts = false, toastSavedY = null, toastGuardUntil = 0, lastUserY = 0, candidateY = 0, stableSince = Date.now(), releaseTimer = null;
  function readY() {
    var se = document.scrollingElement || document.documentElement;
    var y = window.scrollY || window.pageYOffset;
    if (y == null || isNaN(y)) y = se ? se.scrollTop : 0;
    return y || 0;
  }
  function writeY(y) {
    var se = document.scrollingElement || document.documentElement;
    if (se) se.scrollTop = y;
    document.documentElement.scrollTop = y;
    if (document.body) document.body.scrollTop = y;
    try { window.scrollTo({ top: y, left: 0, behavior: "instant" }); } catch (e) { window.scrollTo(0, y); }
  }
  function setToastAnchor(off) {
    var html = document.documentElement, body = document.body;
    if (html) html.style.overflowAnchor = off ? "none" : "";
    if (body) body.style.overflowAnchor = off ? "none" : "";
    if (html) html.style.scrollBehavior = off ? "auto" : "";
  }
  function slotEl() { return document.getElementById("dtp-toast-slot"); }
  function slotOpenHeight() {
    var slot = slotEl();
    return slot ? slot.getBoundingClientRect().height : 0;
  }
  function keepToastScroll() {
    if (toastSavedY === null) return;
    var y = readY();
    var band = Math.max(80, slotOpenHeight() + 16);
    // A real user or test scroll (up, to the top, or well beyond the strip) is left alone.
    if (y < toastSavedY - 2 || y > toastSavedY + band) {
      toastSavedY = null;
      toastGuardUntil = 0;
      setToastAnchor(false);
      return;
    }
    if (Math.abs(y - toastSavedY) > 0.5) writeY(toastSavedY);
  }
  function beginToastGuard(forceY) {
    if (Date.now() - stableSince > 120) lastUserY = candidateY;
    var now = (forceY != null && isFinite(forceY)) ? forceY : readY();
    var band = Math.max(80, slotOpenHeight() + 16);
    if (toastSavedY === null || Date.now() > toastGuardUntil || (forceY != null && isFinite(forceY))) {
      // Prefer the last stable user Y when the page has just been nudged by about a strip height.
      if (forceY != null && isFinite(forceY)) toastSavedY = forceY;
      else if (Math.abs(now - lastUserY) <= 16) toastSavedY = now;
      else if (lastUserY > 16 && Math.abs(now - lastUserY) <= band) toastSavedY = lastUserY;
      else toastSavedY = now;
    }
    toastGuardUntil = Date.now() + 2500;
    setToastAnchor(true);
    keepToastScroll();
  }
  function sampleUserY() {
    if (Date.now() <= toastGuardUntil) return;
    var y = readY();
    if (Math.abs(y - candidateY) > 16) { candidateY = y; stableSince = Date.now(); }
    else if (Date.now() - stableSince > 120) lastUserY = y;
  }
  function noteUserY() {
    if (Date.now() <= toastGuardUntil) return;
    lastUserY = readY();
    candidateY = lastUserY;
    stableSince = Date.now();
  }
  window.addEventListener("scroll", function () {
    if (Date.now() <= toastGuardUntil) keepToastScroll();
    else sampleUserY();
  }, { passive: true });
  // Real user input always wins over the guard, in both directions: a wheel step, a touch drag or a scroll key
  // releases it at once (the guard only exists to undo the strip's own layout shift, not the user's scrolling).
  function releaseGuardForUser() {
    if (toastSavedY === null && Date.now() > toastGuardUntil) return;
    toastSavedY = null;
    toastGuardUntil = 0;
    setToastAnchor(false);
    lastUserY = readY(); candidateY = lastUserY; stableSince = Date.now();
  }
  var SCROLL_KEYS = { ArrowDown: 1, ArrowUp: 1, PageDown: 1, PageUp: 1, Home: 1, End: 1, " ": 1, Spacebar: 1 };
  window.addEventListener("wheel", releaseGuardForUser, { passive: true, capture: true });
  window.addEventListener("touchmove", releaseGuardForUser, { passive: true, capture: true });
  window.addEventListener("keydown", function (e) {
    if (!SCROLL_KEYS[e.key]) return;
    var t = e.target, tag = t && t.tagName ? t.tagName.toLowerCase() : "";
    if (tag === "input" || tag === "textarea" || tag === "select" || (t && t.isContentEditable)) return;
    releaseGuardForUser();
  }, true);
  // Custom split: grey the preview from the first edit until the server has redrawn it (Shiny's debounce plus the round trip leaves
  // the old numbers on screen for a moment, which can look like a wrong split).
  var ssPendTimer = null, ssDoneAt = 0;
  function ssPend() {
    var b = document.getElementById("ss_preview"); if (!b) return;
    if (Date.now() - ssDoneAt < 400) return;   // the server's own echo (it moves the slider to the typed value) is not a new edit
    b.classList.add("ss-pending"); b.setAttribute("aria-busy", "true");
    if (ssPendTimer) clearTimeout(ssPendTimer);
    ssPendTimer = setTimeout(ssDone, 2500);   // safety: an edit that changes nothing never redraws
  }
  function ssDone() {
    ssDoneAt = Date.now();
    if (ssPendTimer) { clearTimeout(ssPendTimer); ssPendTimer = null; }
    var b = document.getElementById("ss_preview"); if (!b) return;
    b.classList.remove("ss-pending"); b.removeAttribute("aria-busy");
  }
  function ssIsEdit(t) {
    if (!t || !t.closest || !t.closest(".modal")) return false;
    var id = t.id || "";
    return /^(ss_cut|ss_cuts|ss_cut_slider|ss_var|ss_k)$/.test(id) || /^ss_g_/.test(id) || !!t.closest(".ss-lvl");
  }
  function bindSS() {
    if (!window.jQuery || document.documentElement.getAttribute("data-dtp-ss")) return !!document.documentElement.getAttribute("data-dtp-ss");
    document.documentElement.setAttribute("data-dtp-ss", "1");
    jQuery(document).on("input change click", function (e) { if (ssIsEdit(e.target)) ssPend(); });
    jQuery(document).on("shiny:value", function (e) { if (e.name === "ss_preview") ssDone(); });
    return true;
  }
  if (!bindSS()) { document.addEventListener("DOMContentLoaded", bindSS); window.addEventListener("load", bindSS); [300, 1000, 2500].forEach(function (ms) { setTimeout(bindSS, ms); }); }
  document.addEventListener("click", noteUserY, true);
  document.addEventListener("change", noteUserY, true);
  document.addEventListener("touchend", noteUserY, true);
  lastUserY = readY();
  candidateY = lastUserY;
  setInterval(function () {
    if (toastSavedY !== null && (Date.now() <= toastGuardUntil || slotOpenHeight() > 1)) keepToastScroll();
    else sampleUserY();
  }, 50);
  function ensureTopWrap() {
    var nav = document.querySelector(".navbar"); if (!nav) return null;
    var wrap = document.getElementById("dtp-top");
    if (!wrap) {
      wrap = document.createElement("div");
      wrap.id = "dtp-top";
      nav.parentNode.insertBefore(wrap, nav);
      wrap.appendChild(nav);
      var slot = document.createElement("div");
      slot.id = "dtp-toast-slot";
      slot.setAttribute("aria-hidden", "true");
      wrap.appendChild(slot);
    }
    var slot = document.getElementById("dtp-toast-slot");
    if (slot && window.ResizeObserver && !slot.getAttribute("data-dtp-ro")) {
      slot.setAttribute("data-dtp-ro", "1");
      new ResizeObserver(function () { keepToastScroll(); }).observe(slot);
    }
    return wrap;
  }
  function releaseToasts() {
    var p = document.getElementById("shiny-notification-panel");
    if (p) { p.classList.remove("dtp-in-slot"); p.style.removeProperty("transform"); }
    // Leave the panel in the slot. Moving it back to the end of the body was
    // scrolling the page to the bottom (the browser tried to keep the panel in view).
    var slot = document.getElementById("dtp-toast-slot");
    var yClose = (toastSavedY !== null) ? toastSavedY : readY();
    if (slot) {
      slot.classList.remove("dtp-open");
      slot.style.height = "0px";
      slot.style.padding = "0px";
      slot.style.overflow = "hidden";
    }
    document.body.classList.remove("dtp-toast-open");
    document.body.style.paddingBottom = "";
    writeY(yClose);
    toastSavedY = null;
    toastGuardUntil = 0;
    setToastAnchor(false);
  }
  function scheduleRelease() {
    if (releaseTimer) clearTimeout(releaseTimer);
    releaseTimer = setTimeout(function () {
      releaseTimer = null;
      var p = document.getElementById("shiny-notification-panel");
      if (!p || !p.children || !p.children.length || window.getComputedStyle(p).display === "none") releaseToasts();
    }, 50);
  }
  function placeToasts() {
    if (placingToasts) return;
    var p = document.getElementById("shiny-notification-panel");
    if (!p || !p.children || !p.children.length || window.getComputedStyle(p).display === "none") {
      // Shiny may create an empty panel first; wait a tick before releasing so a fill in the same turn is kept.
      if (p && Date.now() <= toastGuardUntil) keepToastScroll();
      scheduleRelease();
      return;
    }
    if (releaseTimer) { clearTimeout(releaseTimer); releaseTimer = null; }
    placingToasts = true;
    try {
      ensureTopWrap();
      var slot = document.getElementById("dtp-toast-slot");
      if (!slot) return;
      var alreadyOpen = slot.classList.contains("dtp-open") && slot.getBoundingClientRect().height > 1;
      // Capture Y before the reserved strip changes height. Prefer the Y saved at the
      // bulk/order send, so a table redraw that already nudged scroll is not frozen in.
      if (!alreadyOpen) beginToastGuard(specPageY != null ? specPageY : readY());
      if (p.parentNode !== slot) slot.appendChild(p);
      p.classList.add("dtp-in-slot");
      slot.classList.add("dtp-open");
      slot.style.height = "auto";
      slot.style.padding = "";
      slot.style.overflow = "";
      p.style.setProperty("min-width", "280px", "important");
      p.style.setProperty("max-width", "min(360px, calc(100vw - 24px))", "important");
      p.style.removeProperty("width");
      p.style.removeProperty("visibility");
      avoidToastOverlap();
    } finally {
      placingToasts = false;
      keepToastScroll();
      if (window.requestAnimationFrame) requestAnimationFrame(keepToastScroll);
      setTimeout(keepToastScroll, 0);
      setTimeout(keepToastScroll, 50);
      setTimeout(keepToastScroll, 200);
      setTimeout(keepToastScroll, 400);
      setTimeout(keepToastScroll, 800);
      setTimeout(keepToastScroll, 1100);
      setTimeout(keepToastScroll, 1600);
      setTimeout(keepToastScroll, 2200);
    }
  }
  // v2.0 (AT26): the Guided Studio landing puts workflow buttons near the top of the Data tab, so when the page is
  // scrolled down to the Column roles table the sticky toast strip can sit over them. If the docked toast overlaps a
  // control, label, header or table, move it (visually only, with a transform) to the nearest free spot in view.
  var TOAST_HIT_SEL = "label, input, select, textarea, button, [role=button], header, h1, h2, h3, h4, h5, .navbar, .navbar-header, .navbar-nav, .navbar-brand, #dtp-top, table, thead, th, #bulk-bar, #preview, .preview-wrap, #spec-table, .spec-table, .spec-wrap, .tree-scroll, .card-header";
  function toastHitRects(p) {
    var els = document.querySelectorAll(TOAST_HIT_SEL), out = [];
    for (var i = 0; i < els.length; i++) {
      var el = els[i];
      if (p.contains(el) || el.contains(p) || el.id === "dtp-toast-slot" || el.id === "dtp-toast-rail") continue;
      var pane = el.closest(".tab-pane"); if (pane && getComputedStyle(pane).display === "none") continue;
      var cs = getComputedStyle(el); if (cs.display === "none" || cs.visibility === "hidden") continue;
      var b = el.getBoundingClientRect(); if (b.width < 2 || b.height < 2) continue;
      out.push(b);
    }
    return out;
  }
  function rectHits(rects, x, y, W, H) {
    for (var i = 0; i < rects.length; i++) {
      var b = rects[i];
      if (Math.min(x + W, b.right) - Math.max(x, b.left) > 0 && Math.min(y + H, b.bottom) - Math.max(y, b.top) > 0) return true;
    }
    return false;
  }
  var avoiding = false;
  function avoidToastOverlap() {
    if (avoiding) return;
    var p = document.getElementById("shiny-notification-panel");
    if (!p) return;
    avoiding = true;
    try {
      p.style.removeProperty("transform");
      if (!p.children || !p.children.length || !p.classList.contains("dtp-in-slot") || getComputedStyle(p).display === "none") return;
      var rects = toastHitRects(p);
      var r = p.getBoundingClientRect();
      if (!rectHits(rects, r.left, r.top, r.width, r.height)) return;
      var W = r.width, H = r.height, vw = window.innerWidth, vh = window.innerHeight;
      var best = null, bestD = Infinity;
      for (var y = 4; y <= vh - H - 4; y += 6) {
        for (var x = 4; x <= vw - W - 4; x += 6) {
          var d = Math.abs(y - r.top) + 0.25 * Math.abs(x - r.left);
          if (d >= bestD) continue;
          if (!rectHits(rects, x, y, W, H)) { bestD = d; best = [x, y]; }
        }
      }
      if (best) p.style.setProperty("transform", "translate(" + (best[0] - r.left) + "px," + (best[1] - r.top) + "px)", "important");
    } finally { avoiding = false; }
  }
  function watchToasts() {
    var p = document.getElementById("shiny-notification-panel");
    if (!p) return false;
    if (p.getAttribute("data-dtp-toast")) return true;
    p.setAttribute("data-dtp-toast", "1");
    try { p.scrollIntoView = function () {}; } catch (x) {}
    function placeToastsSoon() { placeToasts(); if (window.requestAnimationFrame) requestAnimationFrame(placeToasts); setTimeout(placeToasts, 60); setTimeout(placeToasts, 200); }
    if (window.MutationObserver) new MutationObserver(function () { placeToastsSoon(); }).observe(p, { childList: true, subtree: true });
    window.addEventListener("resize", placeToasts);
    if (!window.__dtpToastScrollAvoid) { window.__dtpToastScrollAvoid = 1; window.addEventListener("scroll", function () { avoidToastOverlap(); }, { passive: true }); }
    placeToastsSoon();
    return true;
  }
  function armToastWatch() {
    ensureTopWrap();
    window.DTP_placeToasts = placeToasts;
    watchToasts();
    // Keep watching: Shiny removes the panel when the last toast fades, then appends a new one to the body.
    if (window.MutationObserver && !document.documentElement.getAttribute("data-dtp-toast-mo")) {
      document.documentElement.setAttribute("data-dtp-toast-mo", "1");
      new MutationObserver(function () {
        var p = document.getElementById("shiny-notification-panel");
        if (p) watchToasts();
        else scheduleRelease();
      }).observe(document.documentElement, { childList: true, subtree: true });
    }
    document.addEventListener("shiny:sessioninitialized", watchToasts);
    [200, 800, 2000].forEach(function (ms) { setTimeout(watchToasts, ms); });
  }

  document.addEventListener("DOMContentLoaded", function () { ensureTopWrap(); armToastWatch(); });
  if (document.readyState !== "loading") { ensureTopWrap(); armToastWatch(); }
  // ---- v2.2.2 AT50: full-screen Interactive Tree workspace ----
  // The Tree card is promoted to <body> (position: fixed) so no ancestor stacking context can trap it,
  // and the node menu and node drawer are moved to <body> after it so they always paint above it.
  // The live action bar (Split, Prune, Go, Undo, Redo, Reset, Node panel) is moved into the card's top bar,
  // so the same Shiny-bound buttons keep working and keep logging to the R Code tab.
  var fsState = { on: false, moved: [], scrollX: 0, scrollY: 0, treeL: 0, treeT: 0, bar: null };
  function fsCard() { var t = document.querySelector(".tree-tools"); return t && t.closest ? t.closest(".card.gcard") : null; }
  function fsMove(el, dest, before) {
    if (!el || !dest) return;
    var ph = document.createComment("fs-placeholder");
    el.parentNode.insertBefore(ph, el);
    fsState.moved.push({ el: el, ph: ph });
    if (before) dest.insertBefore(el, before); else dest.appendChild(el);
  }
  // M2: while full screen is on, the hidden app behind the workspace cannot take keyboard focus.
  function fsInertOn(card) {
    fsState.inerted = [];
    Array.prototype.forEach.call(document.body.children, function (el) {
      if (el === card || el.id === "node-menu" || el.id === "node-drawer") return;
      if (el.matches && el.matches(".modal, .modal-backdrop, .tooltip, .selectize-dropdown, script, style, link")) return;
      if (el.hasAttribute("inert")) return;
      el.setAttribute("inert", ""); fsState.inerted.push(el);
    });
  }
  function fsInertOff() {
    (fsState.inerted || []).forEach(function (el) { el.removeAttribute("inert"); });
    fsState.inerted = [];
  }
  function fsRelayoutSoon() {
    relayout();
    requestAnimationFrame(function () { relayout(); });
    setTimeout(relayout, 80); setTimeout(relayout, 260);
  }
  function enterFullScreen() {
    if (fsState.on) return;
    var card = fsCard(); if (!card) return;
    var box = card.querySelector(".tree-scroll");
    fsState.scrollX = window.pageXOffset || 0; fsState.scrollY = window.pageYOffset || 0;
    fsState.treeL = box ? box.scrollLeft : 0; fsState.treeT = box ? box.scrollTop : 0;
    fsState.moved = [];
    var body = card.querySelector(":scope > .card-body") || card;
    var tools = card.querySelector(".tree-tools");
    var bar = document.createElement("div"); bar.className = "tree-fs-bar";
    body.insertBefore(bar, tools);
    fsState.bar = bar;
    var actions = document.querySelector(".action-bar");
    if (actions) fsMove(actions, bar);
    fsMove(tools, bar);
    fsMove(card, document.body);
    card.classList.add("tree-fs-card");
    var menu = document.getElementById("node-menu"), drawer = document.getElementById("node-drawer");
    fsMove(menu, document.body);
    fsMove(drawer, document.body);
    document.body.classList.add("tree-fs");
    fsState.on = true;
    fsInertOn(card);
    var fb = document.getElementById("btn_fullscreen"); if (fb) fb.setAttribute("aria-pressed", "true");
    hideTips();
    fsRelayoutSoon();
    // Move keyboard focus into the workspace without popping the button's glossary tooltip.
    var card0 = card; card0.setAttribute("tabindex", "-1"); try { card0.focus({ preventScroll: true }); } catch (e) { card0.focus(); }
  }
  function exitFullScreen() {
    if (!fsState.on) return;
    var card = fsCard();
    for (var i = fsState.moved.length - 1; i >= 0; i--) {
      var m = fsState.moved[i];
      if (m.ph.parentNode) { m.ph.parentNode.insertBefore(m.el, m.ph); m.ph.parentNode.removeChild(m.ph); }
    }
    fsState.moved = [];
    if (fsState.bar && fsState.bar.parentNode) fsState.bar.parentNode.removeChild(fsState.bar);
    fsState.bar = null;
    if (card) card.classList.remove("tree-fs-card");
    fsInertOff();
    document.body.classList.remove("tree-fs");
    fsState.on = false;
    var fb = document.getElementById("btn_fullscreen"); if (fb) fb.setAttribute("aria-pressed", "false");
    hideTips();
    window.scrollTo(fsState.scrollX, fsState.scrollY);
    var box = card && card.querySelector(".tree-scroll");
    fsRelayoutSoon();
    setTimeout(function () {
      window.scrollTo(fsState.scrollX, fsState.scrollY);
      if (box) { box.scrollLeft = fsState.treeL; box.scrollTop = fsState.treeT; drawEdges(); }
    }, 300);
    if (card) { card.removeAttribute("tabindex"); if (document.activeElement === card) card.blur(); }
  }
  window.DTP_FULLSCREEN = { enter: enterFullScreen, exit: exitFullScreen, active: function () { return fsState.on; } };
  document.addEventListener("click", function (e) {
    if (!e.target.closest) return;
    if (e.target.closest("#btn_fullscreen")) { enterFullScreen(); return; }
    if (e.target.closest("#btn_exit_fullscreen")) { exitFullScreen(); return; }
  });
  // Layered Esc: close an open modal, node menu, node drawer or tooltip first; only then leave full screen.
  window.addEventListener("keydown", function (e) {
    if (e.key !== "Escape" || !fsState.on) return;
    if (document.querySelector(".modal.show, .modal.in")) return;   // Bootstrap closes the modal
    var menu = document.getElementById("node-menu");
    if (menu && menu.classList.contains("open")) { closeMenu(); e.preventDefault(); e.stopImmediatePropagation(); return; }
    var drawer = document.getElementById("node-drawer");
    if (drawer && drawer.classList.contains("open")) { setDrawer(false); e.preventDefault(); e.stopImmediatePropagation(); return; }
    if (document.querySelector(".tooltip.show, .tooltip.in")) { hideTips(); e.preventDefault(); e.stopImmediatePropagation(); return; }
    exitFullScreen();
    e.preventDefault(); e.stopImmediatePropagation();
  }, true);
  // M1: leaving the Tree tab while full screen (for example with a keyboard shortcut) returns to the normal view.
  document.addEventListener("shown.bs.tab", function (e) {
    if (!fsState.on) return;
    var a = e.target, v = a && a.getAttribute ? (a.getAttribute("data-value") || "") : "";
    if (v !== "tree") exitFullScreen();
  });

  // S1: while the Focus class dropdown is open, its glossary tooltip must not cover the options.
  function fsFocusDropdownOpen() {
    var f = document.getElementById("focus_class");
    if (f && f.selectize && f.selectize.isOpen) return true;
    return !!document.querySelector(".focus-pick .selectize-input.dropdown-active");
  }
  function fsFocusTipTargets() {
    var out = [], f = document.getElementById("focus_class");
    if (f) out.push(f);
    Array.prototype.forEach.call(document.querySelectorAll(".focus-pick .gtip, .focus-pick.gtip, #focus_ui .gtip"), function (el) { if (out.indexOf(el) < 0) out.push(el); });
    return out;
  }
  function fsHideFocusTips() {
    fsFocusTipTargets().forEach(function (el) {
      var t = window.bootstrap && bootstrap.Tooltip && bootstrap.Tooltip.getInstance(el);
      if (t) try { t.hide(); } catch (e) {}
    });
  }
  document.addEventListener("show.bs.tooltip", function (e) {
    if (!fsState.on || !fsFocusDropdownOpen()) return;
    if (fsFocusTipTargets().indexOf(e.target) >= 0 || (e.target.closest && e.target.closest(".focus-pick"))) e.preventDefault();
  });
  ["mousedown", "click", "focusin", "keydown"].forEach(function (type) {
    document.addEventListener(type, function (e) {
      if (!fsState.on || !e.target.closest || !e.target.closest(".focus-pick")) return;
      setTimeout(function () { if (fsFocusDropdownOpen()) fsHideFocusTips(); }, 0);
      setTimeout(function () { if (fsFocusDropdownOpen()) fsHideFocusTips(); }, 120);
    }, true);
  });

})();

/* v1.5 Indirect Effects (AT39): path-diagram tooltips (hover, focus and tap) and SVG/PNG export. */
(function () {
  var tipEl = null, pinned = null;
  function tipBox() {
    if (!tipEl) { tipEl = document.createElement("div"); tipEl.className = "ie-tip"; tipEl.id = "ie-tip"; tipEl.setAttribute("role", "tooltip"); document.body.appendChild(tipEl); }
    return tipEl;
  }
  function target(e) { var t = e.target; return t && t.closest ? t.closest(".ie-svg-wrap [data-tooltip]") : null; }
  function place(el, x, y) {
    var t = tipBox(), lines = (el.getAttribute("data-tooltip") || "").split("\n");
    t.innerHTML = ""; lines.forEach(function (s, i) { var d = document.createElement("div"); d.textContent = s; if (i === 0) d.className = "ie-tip-title"; t.appendChild(d); });
    t.style.display = "block"; t.style.left = "0px"; t.style.top = "0px";
    var vw = document.documentElement.clientWidth, vh = window.innerHeight, w = t.offsetWidth, h = t.offsetHeight, pad = 8;
    if (x == null) { var r = el.getBoundingClientRect(); x = r.left + r.width / 2; y = r.top; }
    var left = Math.min(Math.max(pad, x - w / 2), vw - w - pad), top = y - h - 12;
    if (top < pad) top = Math.min(vh - h - pad, y + 18);
    t.style.left = Math.round(left) + "px"; t.style.top = Math.round(Math.max(pad, top)) + "px";
    Array.prototype.forEach.call(document.querySelectorAll(".ie-svg-wrap .ie-active"), function (n) { n.classList.remove("ie-active"); });
    el.classList.add("ie-active");
  }
  function hide() { if (tipEl) tipEl.style.display = "none"; pinned = null; Array.prototype.forEach.call(document.querySelectorAll(".ie-svg-wrap .ie-active"), function (n) { n.classList.remove("ie-active"); }); }
  document.addEventListener("mouseover", function (e) { if (pinned) return; var el = target(e); if (el) place(el, e.clientX, e.clientY); });
  document.addEventListener("mousemove", function (e) { if (pinned) return; var el = target(e); if (el) place(el, e.clientX, e.clientY); });
  document.addEventListener("mouseout", function (e) { if (pinned) return; var el = target(e); if (el && !(e.relatedTarget && el.contains(e.relatedTarget))) hide(); });
  document.addEventListener("focusin", function (e) { var el = target(e); if (el) place(el); });
  document.addEventListener("focusout", function (e) { if (target(e) && !pinned) hide(); });
  document.addEventListener("click", function (e) {
    var el = target(e);
    if (el) { if (pinned === el) { hide(); return; } pinned = el; place(el, e.clientX || null, e.clientY || null); return; }
    if (pinned && !(e.target.closest && e.target.closest("#ie-tip"))) hide();
  });
  document.addEventListener("keydown", function (e) { if (e.key === "Escape") hide(); });
  window.addEventListener("scroll", function () { if (tipEl && tipEl.style.display === "block") hide(); }, true);

  function liveSvg() { return document.querySelector("#ie_svg_wrap svg.ie-svg"); }
  function svgText(svg) {
    var c = svg.cloneNode(true), vb = (svg.getAttribute("viewBox") || "0 0 800 400").split(/\s+/).map(Number);
    c.setAttribute("xmlns", "http://www.w3.org/2000/svg"); c.setAttribute("width", vb[2]); c.setAttribute("height", vb[3]); c.removeAttribute("style");
    Array.prototype.forEach.call(c.querySelectorAll(".ie-active"), function (n) { n.classList.remove("ie-active"); });
    return { text: '<?xml version="1.0" encoding="UTF-8"?>\n' + new XMLSerializer().serializeToString(c), w: vb[2], h: vb[3] };
  }
  function save(href, name) { var a = document.createElement("a"); a.href = href; a.download = name; document.body.appendChild(a); a.click(); setTimeout(function () { document.body.removeChild(a); }, 0); }
  window.DTP_IE_EXPORT = { svg: svgText, last: null };
  document.addEventListener("click", function (e) {
    var b = e.target.closest ? e.target.closest(".ie-dl") : null; if (!b) return;
    var svg = liveSvg(); if (!svg) { b.blur(); return; }
    var s = svgText(svg), fmt = b.getAttribute("data-fmt");
    if (fmt === "svg") {
      var url = URL.createObjectURL(new Blob([s.text], { type: "image/svg+xml;charset=utf-8" }));
      window.DTP_IE_EXPORT.last = { fmt: "svg", bytes: s.text.length }; save(url, "indirect_effects_diagram.svg"); setTimeout(function () { URL.revokeObjectURL(url); }, 4000); return;
    }
    var img = new Image(), scale = 2;
    img.onload = function () {
      var cv = document.createElement("canvas"); cv.width = s.w * scale; cv.height = s.h * scale;
      var ctx = cv.getContext("2d"); ctx.fillStyle = "#FFFFFF"; ctx.fillRect(0, 0, cv.width, cv.height); ctx.drawImage(img, 0, 0, cv.width, cv.height);
      var data = cv.toDataURL("image/png"); window.DTP_IE_EXPORT.last = { fmt: "png", bytes: data.length, w: cv.width, h: cv.height }; save(data, "indirect_effects_diagram.png");
    };
    img.onerror = function () { window.DTP_IE_EXPORT.last = { fmt: "png", error: true }; };
    img.src = "data:image/svg+xml;charset=utf-8," + encodeURIComponent(s.text);
  });
})();



/* ---- v2.0 AT41 Guided Studio: grouped sidebar, desktop rail, phone drawer, landing screen ----
   The Bootstrap tab links stay in the (hidden) navbar and still own tab switching, input$tabs and the ticks;
   the sidebar only calls them, so every older hook keeps working. */
(function () {
  "use strict";
  var PHONE_MAX = 768;
  function isPhone() { return window.innerWidth <= PHONE_MAX; }
  function navLink(id) { return document.querySelector('.navbar a[data-value="' + id + '"]'); }
  function goTab(id) {
    var a = navLink(id); if (!a) return false;
    try { if (window.bootstrap && bootstrap.Tab) bootstrap.Tab.getOrCreateInstance(a).show(); else a.click(); } catch (e) { a.click(); }
    return true;
  }
  window.DTP_GO_TAB = goTab;
  function activeTab() { var a = document.querySelector('.navbar a.nav-link.active[data-value]'); return a ? a.getAttribute("data-value") : "data"; }
  function setGroup(g, open) {
    g.classList.toggle("collapsed", !open);
    var h = g.querySelector(".sb-group-head"); if (h) h.setAttribute("aria-expanded", open ? "true" : "false");
  }
  function syncSubs() {
    document.querySelectorAll("#studio-sidebar .sb-sub").forEach(function (s) {
      var r = document.querySelector('input[name="' + s.getAttribute("data-input") + '"]:checked');
      var on = !!r && r.value === s.getAttribute("data-choice");
      s.classList.toggle("on", on); s.setAttribute("aria-pressed", on ? "true" : "false");
    });
  }
  function syncActive() {
    var id = activeTab();
    document.querySelectorAll("#studio-sidebar .sb-item").forEach(function (b) {
      var on = b.getAttribute("data-tab") === id; b.classList.toggle("active", on);
      if (on) b.setAttribute("aria-current", "page"); else b.removeAttribute("aria-current");
    });
    document.querySelectorAll("#studio-sidebar .sb-subs").forEach(function (s) { s.hidden = s.getAttribute("data-for") !== id; });
    var cur = document.querySelector("#studio-sidebar .sb-item.active");
    if (cur) {
      var g = cur.closest(".sb-group");
      if (g && g.classList.contains("collapsed")) setGroup(g, true);
      var t = document.getElementById("mbar-title"); if (t) t.textContent = cur.querySelector(".sb-label").textContent;
      var gl = document.getElementById("mbar-group"); if (gl && g) gl.textContent = g.querySelector(".sb-glabel").textContent;
    }
    document.body.setAttribute("data-tab", id);
    syncSubs();
  }
  function setCollapsed(on) {
    document.body.classList.toggle("sb-collapsed", on);
    var b = document.getElementById("sb_collapse");
    if (b) { b.setAttribute("aria-expanded", on ? "false" : "true"); b.setAttribute("aria-label", on ? "Expand the sidebar" : "Collapse the sidebar"); }
    try { window.sessionStorage.setItem("dtp_sb_collapsed", on ? "1" : "0"); } catch (e) {}
    setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 260);
  }
  function openDrawer(open) {
    document.body.classList.toggle("sb-open", open);
    var b = document.getElementById("sb_open"); if (b) b.setAttribute("aria-expanded", open ? "true" : "false");
    var sb = document.getElementById("studio-sidebar"); if (sb) sb.setAttribute("aria-hidden", (isPhone() && !open) ? "true" : "false");
    if (open) { var c = document.getElementById("sb_close"); if (c) try { c.focus({ preventScroll: true }); } catch (e) {} }
  }
  function markDataset(key) {
    document.querySelectorAll(".ds-card[data-sample]").forEach(function (c) {
      var on = !!key && c.getAttribute("data-sample") === key; c.classList.toggle("active", on); c.setAttribute("aria-pressed", on ? "true" : "false");
    });
  }
  window.DTP_MARK_DATASET = markDataset;
  function toTop() { try { window.scrollTo({ top: 0, left: 0, behavior: "instant" }); } catch (e) { window.scrollTo(0, 0); } }
  function hideTipsSoon() { if (window.bootstrap && bootstrap.Tooltip) document.querySelectorAll(".gtip").forEach(function (el) { var t = bootstrap.Tooltip.getInstance(el); if (t) try { t.hide(); } catch (e) {} }); }

  document.addEventListener("click", function (e) {
    var t = e.target; if (!t || !t.closest) return;
    var it = t.closest("#studio-sidebar .sb-item");
    if (it) { goTab(it.getAttribute("data-tab")); toTop(); if (isPhone()) openDrawer(false); hideTipsSoon(); return; }
    var sub = t.closest("#studio-sidebar .sb-sub");
    if (sub) {
      goTab(sub.parentNode.getAttribute("data-for"));
      var r = document.querySelector('input[name="' + sub.getAttribute("data-input") + '"][value="' + sub.getAttribute("data-choice") + '"]');
      if (r && !r.checked) r.click();
      setTimeout(syncSubs, 30); if (isPhone()) openDrawer(false); return;
    }
    var gh = t.closest("#studio-sidebar .sb-group-head");
    if (gh) {
      var g = gh.closest(".sb-group");
      if (!isPhone() && document.body.classList.contains("sb-collapsed")) { setCollapsed(false); setGroup(g, true); return; }
      setGroup(g, g.classList.contains("collapsed")); return;
    }
    if (t.closest("#sb_collapse")) { setCollapsed(!document.body.classList.contains("sb-collapsed")); hideTipsSoon(); return; }
    if (t.closest("#sb_open")) { openDrawer(!document.body.classList.contains("sb-open")); hideTipsSoon(); return; }
    if (t.closest("#sb_close") || t.closest("#sb-backdrop")) { openDrawer(false); return; }
    var go = t.closest("[data-goto]");
    if (go) { e.preventDefault(); goTab(go.getAttribute("data-goto")); toTop(); hideTipsSoon(); return; }
    var ds = t.closest(".ds-card[data-sample]");
    if (ds) { markDataset(ds.getAttribute("data-sample")); if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("sample_pick", ds.getAttribute("data-sample"), { priority: "event" }); return; }
    var dz = t.closest("#dropzone");
    if (dz && !t.closest(".input-group") && !t.closest(".fmt-badge")) { var inp = dz.querySelector('input[type="file"]'); if (inp) inp.click(); }
  });
  document.addEventListener("keydown", function (e) { if (e.key === "Escape" && document.body.classList.contains("sb-open")) openDrawer(false); });
  document.addEventListener("shown.bs.tab", function () { syncActive(); });
  document.addEventListener("change", function (e) { var n = e.target && e.target.name; if (n === "algorithm" || n === "eda_plot_kind") syncSubs(); });
  var lastPhone = null;
  function onResize() {
    var p = isPhone(); if (p === lastPhone) return; lastPhone = p;
    if (!p) openDrawer(false);
    var sb = document.getElementById("studio-sidebar"); if (sb) sb.setAttribute("aria-hidden", (p && !document.body.classList.contains("sb-open")) ? "true" : "false");
  }
  function initDrop() {
    var dz = document.getElementById("dropzone"); if (!dz || dz.getAttribute("data-dz")) return; dz.setAttribute("data-dz", "1");
    var depth = 0;
    dz.addEventListener("dragenter", function (e) { e.preventDefault(); depth++; dz.classList.add("dz-over"); });
    dz.addEventListener("dragover", function (e) { e.preventDefault(); if (e.dataTransfer) e.dataTransfer.dropEffect = "copy"; });
    dz.addEventListener("dragleave", function () { depth = Math.max(0, depth - 1); if (!depth) dz.classList.remove("dz-over"); });
    dz.addEventListener("drop", function (e) {
      depth = 0; dz.classList.remove("dz-over");
      if (e.target.closest && e.target.closest(".input-group")) return;   // Shiny's own drop target handles it
      e.preventDefault();
      var files = e.dataTransfer && e.dataTransfer.files, inp = dz.querySelector('input[type="file"]');
      if (files && files.length && inp) { try { inp.files = files; inp.dispatchEvent(new Event("change", { bubbles: true })); } catch (x) {} }
    });
  }
  function init() {
    if (document.body.getAttribute("data-studio")) return; document.body.setAttribute("data-studio", "1");
    try { if (window.sessionStorage.getItem("dtp_sb_collapsed") === "1" && !isPhone()) setCollapsed(true); } catch (e) {}
    onResize(); syncActive(); initDrop();
    regHandler();
  }
  var handlerOn = false;
  function regHandler() { if (handlerOn || !(window.Shiny && Shiny.addCustomMessageHandler)) return; handlerOn = true; Shiny.addCustomMessageHandler("dtp_dataset", function (m) { markDataset(m && m.key); }); }
  window.addEventListener("resize", onResize);
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init); else init();
  document.addEventListener("shiny:connected", function () { regHandler(); syncActive(); syncSubs(); });

})();
