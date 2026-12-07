// Status page for cad-cli serve: registry units by wave with per-source status,
// recent jobs, and buttons that queue steps through POST /api/jobs.
import "./style.css";

interface Output {
  items: number;
  path: string;
  recorded_at: string;
}

interface Nar {
  release: string;
  addresses: number;
  residential: number;
  buildings: number;
  residential_buildings: number;
  no_coords: number;
  recorded_at: string;
}

interface UnitRow {
  registry_id: string;
  name: string;
  prov: string;
  wave: string;
  csd_codes: string[];
  nar: Nar | null;
  outputs: Record<string, Output>;
}

interface Job {
  id: number;
  kind: string;
  status: "queued" | "running" | "done" | "failed" | string;
  attempts: number;
  created_at: string;
  finished_at: string | null;
  result: string | null;
  error: string | null;
  request: { units?: string[] | null } | null;
}

type Step = "nar" | "locations" | "odb" | "footprints" | "match" | "lidar-blocks" | "lidar" | "energuide" | "manifest" | "pipeline";

const state: { units: UnitRow[]; jobs: Job[]; out: string; loaded: boolean } = {
  units: [],
  jobs: [],
  out: "data/cad2027",
  loaded: false,
};

function el<K extends keyof HTMLElementTagNameMap>(tag: K, props: Partial<HTMLElementTagNameMap[K]> = {}, children: (Node | string)[] = []): HTMLElementTagNameMap[K] {
  const node = Object.assign(document.createElement(tag), props);
  for (const c of children) node.append(c);
  return node;
}

function byId<T extends HTMLElement>(id: string): T {
  const node = document.getElementById(id);
  if (!node) throw new Error(`missing #${id}`);
  return node as T;
}

const fmt = new Intl.NumberFormat("en-CA");

async function getJson<T>(path: string): Promise<T> {
  const r = await fetch(path, { headers: { Accept: "application/json" } });
  if (!r.ok) throw new Error(`${path}: HTTP ${r.status}`);
  return (await r.json()) as T;
}

async function queue(step: Step, units: string[] | null): Promise<void> {
  const body = { step, out: state.out, units };
  const r = await fetch("/api/jobs", { method: "POST", headers: { "Content-Type": "application/json", Accept: "application/json" }, body: JSON.stringify(body) });
  if (!r.ok) throw new Error(`queue ${step}: HTTP ${r.status}`);
  await refresh();
}

function showError(e: unknown): void {
  const banner = byId("banner");
  banner.textContent = e instanceof Error ? e.message : String(e);
  banner.hidden = false;
  const live = byId("live");
  live.textContent = "offline";
  live.className = "live bad";
}

function hasFootprints(u: UnitRow): boolean {
  return (u.outputs["footprints_odb"]?.items ?? 0) > 0 || (u.outputs["footprints_microsoft"]?.items ?? 0) > 0;
}

function isMissing(u: UnitRow): boolean {
  return !u.nar || !hasFootprints(u) || u.outputs["matched_addresses"] === undefined || u.outputs["lidar_block_coverage"] === undefined || u.outputs["training_audits"] === undefined;
}

function filtered(): UnitRow[] {
  const q = byId<HTMLInputElement>("search").value.trim().toLowerCase();
  const wave = byId<HTMLSelectElement>("wave").value;
  const prov = byId<HTMLSelectElement>("prov").value;
  const missing = byId<HTMLInputElement>("missing").checked;
  return state.units.filter(
    (u) =>
      (!q || u.name.toLowerCase().includes(q) || u.registry_id.toLowerCase().includes(q)) &&
      (!wave || u.wave === wave) &&
      (!prov || u.prov === prov) &&
      (!missing || isMissing(u)),
  );
}

function countCell(n: number | undefined): HTMLTableCellElement {
  if (n === undefined) return el("td", { className: "num none", textContent: "—" });
  return el("td", { className: n === 0 ? "num zero" : "num", textContent: fmt.format(n) });
}

function renderTiles(): void {
  const total = state.units.length;
  const nar = state.units.filter((u) => u.nar).length;
  const fp = state.units.filter(hasFootprints).length;
  const lidar = state.units.filter((u) => (u.outputs["lidar_index"]?.items ?? 0) > 0).length;
  const active = state.jobs.filter((j) => j.status === "queued" || j.status === "running").length;
  const failed = state.jobs.filter((j) => j.status === "failed").length;
  const tile = (label: string, value: number, of?: number) =>
    el("div", { className: "tile" }, [el("div", { className: "label", textContent: label }), el("div", { className: "value" }, [fmt.format(value), ...(of !== undefined ? [el("span", { className: "of", textContent: ` / ${fmt.format(of)}` })] : [])])]);
  byId("tiles").replaceChildren(
    tile("Registry units", total),
    tile("With NAR addresses", nar, total),
    tile("With footprints", fp, total),
    tile("With HRDEM tiles", lidar, total),
    tile("Matched to footprints", state.units.filter((u) => (u.outputs["matched_addresses"]?.items ?? 0) > 0).length, total),
    tile("With training audits", state.units.filter((u) => (u.outputs["training_audits"]?.items ?? 0) > 0).length, total),
    tile("Jobs queued or running", active),
    tile("Failed jobs (recent)", failed),
  );
}

function renderFilters(): void {
  const fill = (id: string, values: string[], label: string) => {
    const sel = byId<HTMLSelectElement>(id);
    const current = sel.value;
    sel.replaceChildren(el("option", { value: "", textContent: label }), ...values.map((v) => el("option", { value: v, textContent: v })));
    sel.value = values.includes(current) ? current : "";
  };
  fill("wave", [...new Set(state.units.map((u) => u.wave))].sort(), "All waves");
  fill("prov", [...new Set(state.units.map((u) => u.prov))].sort(), "All provinces");
}

function renderRows(): void {
  const rows = filtered();
  byId("count").textContent = `${fmt.format(rows.length)} of ${fmt.format(state.units.length)} units`;
  // A step is busy for a unit while a queued or running job of that step covers it (no unit list = every unit).
  const active = state.jobs.filter((j) => j.status === "queued" || j.status === "running");
  const busyFor = (step: Step, id: string) => active.some((j) => j.kind === step && (!j.request?.units || j.request.units.includes(id)));
  byId("rows").replaceChildren(
    ...rows.map((u) => {
      const btn = (step: Step, label: string, needsNar: boolean) =>
        el("button", {
          type: "button",
          className: "secondary",
          textContent: label,
          disabled: (needsNar && !u.nar) || busyFor(step, u.registry_id),
          title: needsNar && !u.nar ? "Run NAR first: this step uses the NAR bounding box" : busyFor(step, u.registry_id) ? `${step} is already queued or running for ${u.registry_id}` : `Queue ${step} for ${u.registry_id}`,
          onclick: () => void queue(step, [u.registry_id]).catch(showError),
        });
      return el("tr", {}, [
        el("td", { className: "id", textContent: u.registry_id }),
        el("td", { textContent: u.name }),
        el("td", { textContent: u.prov }),
        el("td", { textContent: u.wave }),
        countCell(u.nar?.addresses),
        countCell(u.nar?.buildings),
        countCell(u.outputs["footprints_odb"]?.items),
        countCell(u.outputs["footprints_microsoft"]?.items),
        countCell(u.outputs["matched_addresses"]?.items),
        countCell(u.outputs["lidar_index"]?.items),
        countCell(u.outputs["lidar_block_coverage"]?.items),
        countCell(u.outputs["training_audits"]?.items),
        el("td", {}, [el("div", { className: "queue" }, [btn("pipeline", "All steps", false), btn("match", "Match", true), btn("energuide", "Audits", true)])]),
      ]);
    }),
  );
  if (rows.length === 0) byId("rows").replaceChildren(el("tr", {}, [el("td", { colSpan: 13, className: "empty", textContent: state.loaded ? "No units match." : "Loading…" })]));
}

function renderJobs(): void {
  const list = byId("jobs");
  if (state.jobs.length === 0) {
    list.replaceChildren(el("li", { className: "empty", textContent: "No jobs yet." }));
    return;
  }
  list.replaceChildren(
    ...state.jobs.slice(0, 20).map((j) =>
      el("li", {}, [
        el("span", { className: "id", textContent: `#${j.id}` }),
        el("span", { textContent: j.kind }),
        el("span", { className: `pill ${j.status}`, textContent: j.status }),
        el("span", { className: "msg", textContent: j.error ?? j.result ?? "", title: j.error ?? j.result ?? "" }),
        el("span", { className: "when", textContent: new Date(j.finished_at ?? j.created_at).toLocaleString("en-CA") }),
      ]),
    ),
  );
}

function render(): void {
  renderTiles();
  renderRows();
  renderJobs();
}

async function refresh(): Promise<void> {
  const [units, jobs] = await Promise.all([getJson<UnitRow[]>("/api/units"), getJson<{ jobs: Job[] }>("/api/jobs")]);
  state.units = units;
  state.jobs = jobs.jobs;
  state.loaded = true;
  renderFilters();
  render();
  byId("banner").hidden = true;
  const live = byId("live");
  live.textContent = `updated ${new Date().toLocaleTimeString("en-CA")}`;
  live.className = "live ok";
}

async function start(): Promise<void> {
  try {
    const s = await getJson<{ out: string }>("/api/settings");
    state.out = s.out;
    byId("sub").textContent = `Registry units, source status and jobs · output folder ${s.out}`;
  } catch (e) {
    showError(e);
  }
  for (const id of ["search", "wave", "prov", "missing"]) byId(id).addEventListener("input", renderRows);
  byId("bulk").addEventListener("click", () => {
    const ids = filtered().map((u) => u.registry_id);
    if (ids.length === 0) return;
    if (confirm(`Queue one NAR job for ${ids.length} units?`)) void queue("nar", ids).catch(showError);
  });
  render();
  const tick = () => void refresh().catch(showError);
  tick();
  setInterval(tick, 5000);
}

void start();
