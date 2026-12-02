"use strict";

const form = document.querySelector("#export-form");
const field = name => form.elements.namedItem(name);
const status = document.querySelector("#status");
const counts = document.querySelector("#counts");
const canvas = document.querySelector("#footprint");
const placeholder = document.querySelector("#placeholder");
const buttons = [...form.querySelectorAll("button")];
const scenarioLabels = { current: "Current", rcp45: "RCP4.5", rcp85: "RCP8.5" };
const modelLabels = { est: "Established", inv: "Invading" };
let catalog, worker, operation, completedDownload, busy = false;

function showStatus(message, error = false) {
  status.classList.toggle("error", error);
  status.textContent = message;
}

function busyState(state) {
  busy = state;
  buttons.forEach(button => { button.disabled = state; });
}

function asset() {
  return field("scenario").value + "_" + field("model").value;
}

function yearsAvailable() {
  return catalog[asset()].flatMap(batch => batch.years);
}

function setOptions(select, years, fallback) {
  const old = Number(select.value);
  select.replaceChildren(...years.map(year => new Option(year, year)));
  select.value = years.includes(old) ? old : fallback;
}

function updateYears() {
  const available = yearsAvailable();
  setOptions(field("start"), available, available[0]);
  const from = Number(field("start").value);
  const endOptions = available.filter(year => year >= from && (from >= 2030 || year <= 2026));
  setOptions(field("end"), endOptions, from);
  document.querySelector("#years-info").textContent = available.at(-1) < 2030
    ? "Available years 1983–2026." : "Available years 1983–2026 and 2030–2099.";
}

function draw({ width, height, policy, union, count }, custom) {
  canvas.width = width;
  canvas.height = height;
  const context = canvas.getContext("2d");
  const raster = context.createImageData(width, height);
  for (let cell = 0; cell < policy.length; cell++) {
    if (policy[cell] !== 1) continue;
    const offset = cell * 4;
    raster.data.set(custom && union[cell] ? [0, 100, 80, 255] : [158, 186, 177, 255], offset);
  }
  context.putImageData(raster, 0, 0);
  placeholder.hidden = true;
  canvas.hidden = false;
  counts.textContent = custom
    ? count.toLocaleString() + " grid cells in the download footprint across the selected years."
    : count.toLocaleString() + " grid cells in the High-5 50 km buffer.";
}

function save(bytes, filename) {
  const link = document.createElement("a");
  link.href = URL.createObjectURL(new Blob([bytes], { type: "image/tiff" }));
  link.download = filename;
  link.click();
  setTimeout(() => URL.revokeObjectURL(link.href), 60_000);
}

function getWorker() {
  if (worker) return worker;
  worker = new Worker("mask-worker.js");
  worker.onmessage = ({ data }) => {
    if (data.status) showStatus(data.status);
    if (data.footprint) draw(data.footprint, Boolean(operation.file));
    if (data.bytes) {
      save(data.bytes, operation.filename);
      completedDownload = true;
    }
    if (data.done || data.error) {
      busyState(false);
      showStatus(data.error || (completedDownload ? "GeoTIFF download started." : ""), Boolean(data.error));
    }
  };
  worker.onerror = () => {
    worker.terminate();
    worker = null;
    busyState(false);
    showStatus("The browser could not start the GIS processor. The original 50 km batches are available below.", true);
  };
  return worker;
}

function submit(action) {
  if (busy) return;
  const first = Number(field("start").value);
  const last = Number(field("end").value);
  const file = field("mask").files[0];
  if (file && !/\.(zip|tiff?)$/i.test(file.name)) {
    showStatus("Choose a polygon ZIP or a GeoTIFF.", true);
    return;
  }
  const selection = {
    asset: asset(), years: yearsAvailable().filter(year => year >= first && year <= last),
    file, suitable: Number(field("suitable_value").value || "1"),
    override: field("band_years").value.trim(), action,
    filename: "RUSTMapper_" + asset() + "_" + first + "-" + last + "_High5_50km.tif"
  };
  completedDownload = false;
  operation = selection;
  busyState(true);
  showStatus(file ? "Aligning suitability mask…" : "Loading the High-5 footprint…");
  getWorker().postMessage(selection);
}

function addBatchLinks() {
  const list = document.querySelector("#batches");
  for (const [key, batches] of Object.entries(catalog)) {
    const [scenario, model] = key.split("_");
    for (const batch of batches) {
      const item = document.createElement("li");
      const link = document.createElement("a");
      link.href = "data/" + batch.file;
      link.download = batch.file;
      link.textContent = scenarioLabels[scenario] + " · " + modelLabels[model] + " · " +
        batch.years[0] + "–" + batch.years.at(-1);
      item.append(link);
      list.append(item);
    }
  }
}

form.addEventListener("submit", event => {
  event.preventDefault();
  submit(event.submitter?.value || "download");
});
field("mask").addEventListener("change", () => {
  const filename = field("mask").files[0]?.name || "";
  document.querySelector("#raster-fields").hidden = !/\.tiff?$/i.test(filename);
});

async function loadCatalog() {
  const response = await fetch("data/catalog.json");
  if (!response.ok) throw new Error("The public data catalog could not be loaded.");
  catalog = await response.json();
  for (const name of ["scenario", "model", "start"]) field(name).addEventListener("change", updateYears);
  updateYears();
  addBatchLinks();
  submit("preview");
}

loadCatalog().catch(error => showStatus(error.message, true));
