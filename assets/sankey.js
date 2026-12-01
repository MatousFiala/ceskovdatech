// Draft Sankey renderer for the energy balance (not part of Charta yet).
// <figure data-sankey="id1,id2" data-sankey-tabs="Label 1|Label 2"></figure> reads chart_data/{id}.json
// (written by write_sankey() in R/10_energetika.R): nodes {id, col, colour, loss}, links {source, target, value}.
const root = new URL("..", import.meta.url);
const fmt = new Intl.NumberFormat("cs-CZ", { maximumFractionDigits: 0 });
const NS = "http://www.w3.org/2000/svg";
const el = (tag, attrs = {}, parent) => {
  const e = document.createElementNS(NS, tag);
  for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
  if (parent) parent.appendChild(e);
  return e;
};

function layout(spec, width) {
  const nodeW = 12, pad = 10, top = 4, labelW = 200;
  const cols = Math.max(...spec.nodes.map((n) => n.col)) + 1;
  const nodes = new Map(spec.nodes.map((n, i) => [n.id, { ...n, i, inV: 0, outV: 0, ins: [], outs: [] }]));
  const links = spec.links.map((l) => ({ ...l, s: nodes.get(l.source), t: nodes.get(l.target) }));
  for (const l of links) { l.s.outV += l.value; l.s.outs.push(l); l.t.inV += l.value; l.t.ins.push(l); }
  for (const n of nodes.values()) n.value = Math.max(n.inV, n.outV);
  const byCol = d3.groups([...nodes.values()], (n) => n.col).sort((a, b) => a[0] - b[0]);
  const height = spec.links.length > 55 ? 720 : spec.links.length > 20 ? 560 : 440;
  const k = d3.min(byCol, ([, ns]) => (height - pad * (ns.length - 1)) / d3.sum(ns, (n) => n.value));
  const step = (width - labelW - nodeW) / (cols - 1);
  for (const [c, ns] of byCol) {
    let y = top;
    for (const n of ns.sort((a, b) => a.i - b.i)) {
      n.x = c * step; n.y = y; n.h = Math.max(1, n.value * k); y += n.h + pad;
    }
  }
  for (const n of nodes.values()) {
    let y = n.y;
    for (const l of n.outs.sort((a, b) => a.t.y - b.t.y)) { l.sy = y; l.w = l.value * k; y += l.w; }
    y = n.y;
    for (const l of n.ins.sort((a, b) => a.s.y - b.s.y)) { l.ty = y; y += l.value * k; }
  }
  return { nodes: [...nodes.values()], links, height: height + top * 2, nodeW, cols };
}

function draw(body, spec) {
  body.innerHTML = "";
  const width = Math.max(560, body.clientWidth || 800);
  const L = layout(spec, width);
  const svg = el("svg", { viewBox: `0 0 ${width} ${L.height}`, width, height: L.height, role: "img", "aria-label": spec.title }, body);
  svg.style.fontFamily = "var(--sans, Inter, system-ui, sans-serif)";
  const gL = el("g", {}, svg), gN = el("g", {}, svg), gT = el("g", {}, svg);
  const paths = L.links.map((l) => {
    const x0 = l.s.x + L.nodeW, x1 = l.t.x, xm = (x0 + x1) / 2;
    const d = `M${x0},${l.sy}C${xm},${l.sy} ${xm},${l.ty} ${x1},${l.ty}L${x1},${l.ty + l.w}C${xm},${l.ty + l.w} ${xm},${l.sy + l.w} ${x0},${l.sy + l.w}Z`;
    const colour = l.t.loss ? "#c9c5bc" : l.s.colour;
    const p = el("path", { d, fill: colour, "fill-opacity": 0.38 }, gL);
    el("title", {}, p).textContent = `${l.source} → ${l.target.trim()}: ${fmt.format(l.value)} ${spec.unit}`;
    p.addEventListener("mouseenter", () => p.setAttribute("fill-opacity", 0.7));
    p.addEventListener("mouseleave", () => p.setAttribute("fill-opacity", 0.38));
    return { p, l };
  });
  for (const n of L.nodes) {
    const r = el("rect", { x: n.x, y: n.y, width: L.nodeW, height: n.h, fill: n.colour }, gN);
    el("title", {}, r).textContent = `${n.id.trim()}: ${fmt.format(n.value)} ${spec.unit}`;
    r.style.cursor = "pointer";
    r.addEventListener("mouseenter", () => paths.forEach(({ p, l }) => p.setAttribute("fill-opacity", l.s === n || l.t === n ? 0.7 : 0.08)));
    r.addEventListener("mouseleave", () => paths.forEach(({ p }) => p.setAttribute("fill-opacity", 0.38)));
    if (n.h < 6 && n.value < 4) continue;
    const t = el("text", { x: n.x + L.nodeW + 5, y: n.y + n.h / 2, dy: "0.35em", "font-size": 11.5, fill: "var(--text-primary, #161616)",
      stroke: "var(--bg, #FBFAF7)", "stroke-width": 3, "paint-order": "stroke", "pointer-events": "none" }, gT);
    t.textContent = `${n.id.trim()} `;
    el("tspan", { fill: "var(--text-muted, #6B675F)" }, t).textContent = fmt.format(n.value);
  }
}

async function render(fig) {
  const ids = fig.dataset.sankey.split(",");
  const labels = (fig.dataset.sankeyTabs || "").split("|");
  const specs = await Promise.all(ids.map((id) => fetch(new URL(`chart_data/${id}.json`, root)).then((r) => r.json())));
  fig.classList.add("chart-card");
  fig.innerHTML = `<div class="chart-head"><div><h3 class="chart-title"></h3><p class="chart-subtitle"></p></div>
    <div class="chart-controls"><div class="chart-tabs"></div></div></div><div class="chart-body"></div>
    <p class="chart-subtitle chart-sankey-source"></p>`;
  const body = fig.querySelector(".chart-body");
  let current = 0;
  const show = (i) => {
    current = i;
    const s = specs[i];
    fig.querySelector(".chart-title").textContent = s.title;
    fig.querySelector(".chart-subtitle").textContent = s.subtitle;
    fig.querySelector(".chart-sankey-source").textContent = `Zdroj: ${s.source.map((x) => `${x.name} (${x.dataset})`).join(", ")}. ${s.data_note}`;
    fig.querySelectorAll(".chart-tab").forEach((b, j) => b.setAttribute("aria-pressed", j === i));
    draw(body, s);
  };
  const tabs = fig.querySelector(".chart-tabs");
  if (specs.length < 2) tabs.hidden = true;
  specs.forEach((s, i) => {
    const b = document.createElement("button");
    b.className = "chart-tab"; b.type = "button"; b.textContent = labels[i] || s.id;
    b.addEventListener("click", () => show(i));
    tabs.appendChild(b);
  });
  show(0);
  let lastW = body.clientWidth;
  new ResizeObserver(() => { if (Math.abs(body.clientWidth - lastW) > 4) { lastW = body.clientWidth; draw(body, specs[current]); } }).observe(body);
}

document.querySelectorAll("figure[data-sankey]").forEach(render);
