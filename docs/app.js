(() => {
  "use strict";
  const D = window.DATA;
  const H = D.headline;
  const NS = "http://www.w3.org/2000/svg";
  const COLORS = { low: "#c4402a", other: "#5a626d", placebo: "#8f887c", fix: "#1f6b72" };
  const YEARS = [1997, 1998, 1999, 2000, 2001, 2002];
  const yearLabel = (y) => `${String(y - 1).slice(2)}/${String(y).slice(2)}`;
  const tooltip = document.getElementById("tooltip");

  // ---------- formatting ----------
  const minus = (s) => s.replace("-", "−");
  const pts = (v, d = 1) => minus((v > 0 ? "+" : "") + (v * 100).toFixed(d));
  const pct = (v, d = 1) => minus((v > 0 ? "+" : "") + (v * 100).toFixed(d)) + "%";
  const gbp = (v) => "£" + v.toLocaleString("en-GB");
  const isClear = (b, se) => Math.abs(b / se) > 1.96;

  // ---------- tiny SVG helpers ----------
  function el(tag, attrs = {}, parent) {
    const n = document.createElementNS(NS, tag);
    for (const k in attrs) n.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(n);
    return n;
  }
  const lin = (d0, d1, r0, r1) => (v) => r0 + ((v - d0) / (d1 - d0)) * (r1 - r0);
  const path = (pts) => pts.map((p, i) => (i ? "L" : "M") + p[0].toFixed(1) + "," + p[1].toFixed(1)).join("");
  function text(parent, x, y, str, cls, anchor = "start", fill) {
    const t = el("text", { x, y, class: cls, "text-anchor": anchor }, parent);
    if (fill) t.style.fill = fill;
    t.textContent = str;
    return t;
  }

  function showTip(html, clientX, clientY) {
    tooltip.innerHTML = html;
    tooltip.hidden = false;
    const r = tooltip.getBoundingClientRect();
    let x = clientX + 14, y = clientY - r.height - 12;
    if (x + r.width > window.innerWidth - 8) x = clientX - r.width - 14;
    if (y < 56) y = clientY + 16;
    tooltip.style.left = x + "px";
    tooltip.style.top = y + "px";
  }
  const hideTip = () => { tooltip.hidden = true; };

  // ---------- fill static numbers ----------
  const fills = {
    wage: pct(H.wage.b, 0),
    profit: pts(H.profit.b) + " pts",
    corrected: pts(H.corrected.b) + " pts",
    profitShort: pts(H.profit.b),
    correctedShort: pts(H.corrected.b),
    nFirms: H.n_firms.toLocaleString("en-GB"),
    nObs: H.n_obs.toLocaleString("en-GB"),
    initLow: (H.init_margin_low * 100).toFixed(1) + "%",
    initOther: (H.init_margin_other * 100).toFixed(1) + "%",
  };
  document.querySelectorAll("[data-fill]").forEach((n) => { n.textContent = fills[n.dataset.fill]; });

  // =====================================================================
  // Chart A: six years, two groups
  // =====================================================================
  const A = { metric: "pay", cf: false };
  const groups = { low: {}, other: {} };
  D.yearly.forEach((r) => { groups[r.low ? "low" : "other"][r.year] = r; });

  function seriesA(metric) {
    const get = (g, y) => metric === "pay"
      ? Math.exp(groups[g][y].lnw - groups[g][1999].lnw) - 1
      : groups[g][y].margin;
    const low = YEARS.map((y) => get("low", y));
    const other = YEARS.map((y) => get("other", y));
    // "No minimum wage" path: low-wage firms from 1998/99 on, moving like the other firms
    const cf = YEARS.map((y, i) => (y < 1999 ? null : low[2] + (other[i] - other[2])));
    return { low, other, cf };
  }

  const captionsA = {
    pay: "Average pay per worker, change since 1998/99 (the last year before the law). Raw averages without controls; later years also include two rises of the minimum wage (Oct 2000 and Oct 2001) and firms entering or leaving the data. With controls the paper estimates +9%.",
    margin: "Average profit margin (profit before interest, tax and depreciation ÷ sales). Raw averages without controls. Note how high the low-wage firms start, and that their margin peaks right before the law.",
  };

  function drawA() {
    const host = document.getElementById("chartA-plot");
    const W = host.clientWidth;
    const small = W < 560;
    const Hh = small ? 290 : 360;
    const m = { t: 30, r: small ? 76 : 128, b: 34, l: small ? 38 : 46 };
    host.innerHTML = "";
    const svg = el("svg", { viewBox: `0 0 ${W} ${Hh}`, height: Hh }, host);
    const s = seriesA(A.metric);
    const isPay = A.metric === "pay";
    const yDom = isPay ? [-0.1, 0.6] : [0, 0.16];
    const yTicks = isPay ? [-0.1, 0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6] : [0, 0.04, 0.08, 0.12, 0.16];
    const x = lin(0, YEARS.length - 1, m.l + 10, W - m.r);
    const y = lin(yDom[0], yDom[1], Hh - m.b, m.t);

    // after-law band
    const xLaw = (x(2) + x(3)) / 2;
    el("rect", { x: xLaw, y: m.t - 18, width: W - m.r + 6 - xLaw, height: Hh - m.b - m.t + 18, class: "policy-band" }, svg);
    el("line", { x1: xLaw, x2: xLaw, y1: m.t - 18, y2: Hh - m.b, class: "policy-line" }, svg);
    text(svg, xLaw + 8, m.t - 5, small ? "£3.60 floor" : "Minimum wage £3.60/hour, April 1999", "annot-strong");

    const grid = el("g", { class: "grid axis" }, svg);
    yTicks.forEach((t) => {
      el("line", { x1: m.l, x2: W - m.r + 6, y1: y(t), y2: y(t), class: t === 0 && isPay ? "zero" : "" }, grid);
      text(grid, m.l - 8, y(t) + 4, isPay ? pct(t, 0).replace("+", "") : (t * 100).toFixed(0) + "%", "", "end");
    });
    const xa = el("g", { class: "axis" }, svg);
    YEARS.forEach((yr, i) => text(xa, x(i), Hh - m.b + 20, yearLabel(yr), "", "middle"));

    // gap between actual and counterfactual
    if (A.cf) {
      const top = [], bot = [];
      for (let i = 2; i < YEARS.length; i++) { top.push([x(i), y(s.cf[i])]); bot.push([x(i), y(s.low[i])]); }
      el("path", { d: path(top.concat(bot.reverse())) + "Z", fill: "rgba(196,64,42,0.12)" }, svg);
      el("path", { d: path(top), fill: "none", stroke: COLORS.low, "stroke-width": 2, "stroke-dasharray": "5 5" }, svg);
      const i = 4, mid = (s.cf[i] + s.low[i]) / 2;
      const gap = s.low[i] - s.cf[i];
      if (!small) text(svg, x(i) + 10, y(mid) + 4, `gap ${isPay ? pts(gap, 0) + " pts" : pts(gap) + " pts"}`, "annot-strong", "start", COLORS.low);
      text(svg, x(5) + 8, y(s.cf[5]) + 4, small ? "no law" : "without the law", "annot", "start", COLORS.low);
    }

    [["other", COLORS.other], ["low", COLORS.low]].forEach(([g, c]) => {
      const pts_ = YEARS.map((_, i) => [x(i), y(s[g][i])]);
      el("path", { d: path(pts_), fill: "none", stroke: c, "stroke-width": 2.5, "stroke-linejoin": "round" }, svg);
      pts_.forEach((p) => el("circle", { cx: p[0], cy: p[1], r: 3.5, fill: "#fff", stroke: c, "stroke-width": 2 }, svg));
    });

    // direct labels at the line ends, nudged apart if they collide
    let yl = y(s.low[5]), yo = y(s.other[5]);
    if (Math.abs(yl - yo) < 34) { const mid = (yl + yo) / 2; const sgn = yl < yo ? -1 : 1; yl = mid + sgn * 17; yo = mid - sgn * 17; }
    const fmtEnd = (v) => (isPay ? pct(v, 0) : (v * 100).toFixed(1) + "%");
    [["low", yl, small ? "Low-wage" : "Low-wage firms"], ["other", yo, small ? "Other" : "Other firms"]].forEach(([g, yy, lab]) => {
      text(svg, x(5) + 12, yy - 2, lab, "end-label", "start", COLORS[g]);
      text(svg, x(5) + 12, yy + 13, fmtEnd(s[g][5]), "end-value", "start", COLORS[g]);
    });
    if (A.cf) {
      // keep the "without the law" label clear of the end labels
      const lbl = svg.querySelectorAll(".annot");
      const last = lbl[lbl.length - 1];
      if (last && Math.abs(+last.getAttribute("y") - yl) < 26) last.setAttribute("y", yl + 30);
    }

    // hover: nearest year
    const guide = el("line", { y1: m.t - 18, y2: Hh - m.b, stroke: "#1c2026", "stroke-width": 1, opacity: 0 }, svg);
    const hit = el("rect", { x: m.l, y: 0, width: W - m.l - m.r + 10, height: Hh, fill: "transparent" }, svg);
    const pickYear = (ev) => {
      const r = svg.getBoundingClientRect();
      const px = ((ev.clientX - r.left) / r.width) * W;
      let best = 0;
      YEARS.forEach((_, i) => { if (Math.abs(x(i) - px) < Math.abs(x(best) - px)) best = i; });
      return best;
    };
    hit.addEventListener("pointermove", (ev) => {
      const i = pickYear(ev);
      guide.setAttribute("x1", x(i)); guide.setAttribute("x2", x(i)); guide.setAttribute("opacity", 0.25);
      const f = (v) => (isPay ? pct(v, 1) : (v * 100).toFixed(1) + "%");
      const yr = YEARS[i];
      let html = `<b>${yearLabel(yr)}</b>${yr >= 2000 ? " · after the law" : ""}<br>` +
        `<span class="dot" style="background:${COLORS.low}"></span>Low-wage firms ${f(s.low[i])} <span style="opacity:.6">(${groups.low[yr].n} firms)</span><br>` +
        `<span class="dot" style="background:${COLORS.other}"></span>Other firms ${f(s.other[i])} <span style="opacity:.6">(${groups.other[yr].n})</span>`;
      if (A.cf && s.cf[i] !== null && i > 2) html += `<br><span class="dot" style="background:transparent;border:1.5px dashed ${COLORS.low}"></span>Without the law ${f(s.cf[i])}`;
      showTip(html, ev.clientX, ev.clientY);
    });
    hit.addEventListener("pointerleave", () => { guide.setAttribute("opacity", 0); hideTip(); });

    document.getElementById("chartA-caption").textContent = captionsA[A.metric];
  }

  document.querySelectorAll("#chartA [data-metric]").forEach((b) => b.addEventListener("click", () => {
    A.metric = b.dataset.metric;
    document.querySelectorAll("#chartA [data-metric]").forEach((o) => o.setAttribute("aria-pressed", o === b));
    drawA();
  }));
  document.getElementById("cfToggle").addEventListener("change", (e) => { A.cf = e.target.checked; drawA(); });

  // =====================================================================
  // Chart B: effect on profits across cutoffs
  // =====================================================================
  const B = { cutoff: 12000, step: 1 };
  const C = D.cutoffs;
  const byCutoff = (c) => C.find((r) => r.cutoff === c);
  const SERIES = [
    { key: "profit", label: "Paper's method", color: COLORS.low, step: 1 },
    { key: "placebo", label: "Fake policy, 1996", color: COLORS.placebo, step: 2, dash: "6 5" },
    { key: "corrected", label: "Our correction", color: COLORS.fix, step: 3 },
  ];
  const stepTexts = {
    1: "Red line: the paper's estimate for every possible cutoff. It is below zero at every cutoff (margins fell more in low-wage firms) and clearly so up to about £13,700. At the paper's £12,000 it is −2.9 points.",
    2: "Grey line: the same analysis for a law that never happened, pretending it started in April 1996. A fake law should show no effect, yet low-wage firms look different at almost every cutoff. The groups were not moving in parallel.",
    3: "Teal line: the paper's method, but comparing firms that were equally profitable before the law. The fall in margins disappears at every cutoff.",
  };

  function drawB() {
    const host = document.getElementById("chartB-plot");
    const W = host.clientWidth;
    const small = W < 560;
    const Hh = small ? 300 : 380;
    const m = { t: 16, r: small ? 12 : 128, b: 34, l: small ? 40 : 48 };
    host.innerHTML = "";
    const svg = el("svg", { viewBox: `0 0 ${W} ${Hh}`, height: Hh }, host);
    const x = lin(10000, 16000, m.l, W - m.r);
    const y = lin(-0.07, 0.07, Hh - m.b, m.t);
    const clip = el("clipPath", { id: "plotClip" }, el("defs", {}, svg));
    el("rect", { x: m.l, y: m.t, width: W - m.r - m.l, height: Hh - m.b - m.t }, clip);

    const grid = el("g", { class: "grid axis" }, svg);
    [-0.06, -0.04, -0.02, 0, 0.02, 0.04, 0.06].forEach((t) => {
      el("line", { x1: m.l, x2: W - m.r, y1: y(t), y2: y(t), class: t === 0 ? "zero" : "" }, grid);
      text(grid, m.l - 8, y(t) + 4, t === 0 ? "0" : pts(t, 0), t === 0 ? "annot-strong" : "", "end");
    });
    const xa = el("g", { class: "axis" }, svg);
    (small ? [10000, 12000, 14000, 16000] : [10000, 11000, 12000, 13000, 14000, 15000, 16000])
      .forEach((t) => text(xa, x(t), Hh - m.b + 20, "£" + t / 1000 + "k", "", "middle"));
    text(svg, m.l + 4, y(-0.06) + 4, small ? "↓ margins fell" : "↓ margins fell more in low-wage firms", "annot");

    // paper's own cutoff
    el("line", { x1: x(12000), x2: x(12000), y1: m.t, y2: Hh - m.b, stroke: "#cfc8bb", "stroke-dasharray": "2 3" }, svg);

    const visible = SERIES.filter((sr) => sr.step <= B.step);
    visible.forEach((sr) => {
      const up = C.map((r) => [x(r.cutoff), y(r[sr.key] + 1.96 * r[sr.key + "_se"])]);
      const lo = C.map((r) => [x(r.cutoff), y(r[sr.key] - 1.96 * r[sr.key + "_se"])]).reverse();
      el("path", { d: path(up.concat(lo)) + "Z", fill: sr.color, opacity: sr.key === "placebo" ? 0.08 : 0.1, "clip-path": "url(#plotClip)" }, svg);
    });
    visible.forEach((sr) => {
      const line = C.map((r) => [x(r.cutoff), y(r[sr.key])]);
      const a = { d: path(line), fill: "none", stroke: sr.color, "stroke-width": 2.5, "stroke-linejoin": "round" };
      if (sr.dash) a["stroke-dasharray"] = sr.dash;
      el("path", a, svg);
      if (!small) {
        const last = C[C.length - 1][sr.key];
        text(svg, x(16000) + 10, y(last) + 4, sr.label, "end-label", "start", sr.color);
      }
    });

    // cutoff marker
    const r = byCutoff(B.cutoff);
    const cx = x(B.cutoff);
    el("line", { x1: cx, x2: cx, y1: m.t, y2: Hh - m.b, stroke: "#1c2026", "stroke-width": 1.5 }, svg);
    const tagW = 62;
    const tagX = Math.min(Math.max(cx - tagW / 2, m.l), W - m.r - tagW);
    el("rect", { x: tagX, y: Hh - m.b + 6, width: tagW, height: 20, rx: 4, fill: "#1c2026" }, svg);
    text(svg, tagX + tagW / 2, Hh - m.b + 20, gbp(B.cutoff), "end-value", "middle", "#fff");
    visible.forEach((sr) => {
      el("circle", { cx, cy: y(r[sr.key]), r: 5, fill: sr.color, stroke: "#fff", "stroke-width": 2 }, svg);
    });

    // drag to set cutoff
    const setFromEvent = (ev) => {
      const b = svg.getBoundingClientRect();
      const px = ((ev.clientX - b.left) / b.width) * W;
      const v = Math.round((10000 + ((px - m.l) / (W - m.r - m.l)) * 6000) / 100) * 100;
      setCutoff(Math.min(16000, Math.max(10000, v)));
    };
    let dragging = false;
    svg.addEventListener("pointerdown", (ev) => { dragging = true; svg.setPointerCapture(ev.pointerId); setFromEvent(ev); });
    svg.addEventListener("pointermove", (ev) => { if (dragging) setFromEvent(ev); });
    svg.addEventListener("pointerup", () => { dragging = false; });
    svg.style.cursor = "ew-resize";

    if (small) {
      // compact legend above the chart on phones (HTML, so it can wrap)
      const lg = document.createElement("div");
      lg.className = "legend";
      lg.innerHTML = visible.map((sr) => `<span style="color:${sr.color}">${keySvg(sr.color, sr.dash)}${sr.label}</span>`).join("");
      host.insertBefore(lg, svg);
    }
  }

  function keySvg(color, dash) {
    return `<svg width="16" height="6" aria-hidden="true" style="flex:none"><line x1="0" x2="16" y1="3" y2="3" stroke="${color}" stroke-width="3" ${dash ? `stroke-dasharray="4 3"` : ""}/></svg>`;
  }

  function drawTable() {
    const r = byCutoff(B.cutoff);
    document.getElementById("tableCutoff").textContent = gbp(B.cutoff);
    const rows = [
      { name: "Pay", sub: "low-wage vs other firms, % change", b: r.wage, se: r.wage_se, unit: "pct", color: "transparent", step: 1 },
      { name: "Profit margin, paper's method", sub: "percentage points", b: r.profit, se: r.profit_se, unit: "pts", color: COLORS.low, step: 1 },
      { name: "Fake policy in April 1996", sub: "placebo, percentage points", b: r.placebo, se: r.placebo_se, unit: "pts", color: COLORS.placebo, dash: true, step: 2, placebo: true },
      { name: "Profit margin, our correction", sub: "comparing equally profitable firms", b: r.corrected, se: r.corrected_se, unit: "pts", color: COLORS.fix, step: 3 },
    ];
    const f = (v, u) => (u === "pct" ? pts(v) + "%" : pts(v));
    document.getElementById("resultsBody").innerHTML = rows.map((row) => {
      const clear = isClear(row.b, row.se);
      let v;
      if (row.placebo) v = clear ? `<span class="verdict warn">Should be zero, isn't</span>` : `<span class="verdict zero">Zero, as it should be</span>`;
      else v = clear ? `<span class="verdict clear">${row.b > 0 ? "Clear rise" : "Clear fall"}</span>` : `<span class="verdict zero">Could be zero</span>`;
      const lo = row.b - 1.96 * row.se, hi = row.b + 1.96 * row.se;
      return `<tr class="${row.step > B.step ? "dim" : ""}">
        <td><span class="row-name">${keySvg(row.color, row.dash)}<span>${row.name}<span class="row-sub">${row.sub}</span></span></span></td>
        <td class="num">${f(row.b, row.unit)}</td>
        <td class="num">${(row.se * 100).toFixed(1)}</td>
        <td class="num">${f(lo, row.unit)} to ${f(hi, row.unit)}</td>
        <td>${v}</td></tr>`;
    }).join("");
  }

  const slider = document.getElementById("cutoff");
  function setCutoff(v) {
    if (v === B.cutoff) return;
    B.cutoff = v;
    slider.value = v;
    updateB();
  }
  function updateB() {
    const r = byCutoff(B.cutoff);
    document.getElementById("cutoffOut").textContent = gbp(B.cutoff);
    document.getElementById("nLowOut").textContent = r.n_low;
    slider.setAttribute("aria-valuetext", `${gbp(B.cutoff)}, ${r.n_low} low-wage firms`);
    drawB();
    drawTable();
  }
  slider.addEventListener("input", () => setCutoff(+slider.value));
  document.getElementById("resetCutoff").addEventListener("click", () => setCutoff(12000));

  document.querySelectorAll("#chartB [data-step]").forEach((b) => b.addEventListener("click", () => {
    B.step = +b.dataset.step;
    document.querySelectorAll("#chartB [data-step]").forEach((o) => o.setAttribute("aria-pressed", o === b));
    document.getElementById("stepText").textContent = stepTexts[B.step];
    updateB();
  }));
  document.getElementById("stepText").textContent = stepTexts[1];

  // =====================================================================
  // Quick picks in the exam questions
  // =====================================================================
  document.querySelectorAll(".pick").forEach((box) => {
    const fb = box.querySelector(".pick-fb");
    box.querySelectorAll("button").forEach((b) => b.addEventListener("click", () => {
      const val = b.dataset.val;
      box.querySelectorAll("button").forEach((o) => o.classList.remove("right", "wrong"));
      b.classList.add(val === box.dataset.correct ? "right" : "wrong");
      fb.textContent = box.dataset[val];
    }));
  });

  // ---------- draw + redraw on resize ----------
  drawA();
  updateB();
  let lastW = 0;
  new ResizeObserver((entries) => {
    const w = Math.round(entries[0].contentRect.width);
    if (w !== lastW) { lastW = w; drawA(); drawB(); }
  }).observe(document.getElementById("chartA-plot"));
  window.addEventListener("scroll", hideTip, { passive: true });
})();
