const rootLabel = document.querySelector("#root");
const statusLabel = document.querySelector("#status");
const gallery = document.querySelector("#gallery");
const filterInput = document.querySelector("#filter");
const preview = document.querySelector("#preview");
const previewImage = document.querySelector("#preview-image");
const previewLabel = document.querySelector("#preview-label");

let assets = [];
let previewUrl = null;
let refreshId = 0;

async function rpc(name, arg) {
  let reply = await window.__ocaml_ipc.call(name, arg);
  if (typeof reply === "string") reply = JSON.parse(reply);
  if (!reply || reply.status !== "ok") {
    const message = reply?.message ?? reply?.error ?? "Native request failed";
    throw new Error(typeof message === "string" ? message : JSON.stringify(message));
  }
  return reply.value;
}

function formatSize(bytes) {
  if (bytes < 1024) return `${bytes} B`;
  const units = ["KiB", "MiB", "GiB"];
  let size = bytes;
  let unit = -1;
  do {
    size /= 1024;
    unit += 1;
  } while (size >= 1024 && unit < units.length - 1);
  return `${size.toFixed(1)} ${units[unit]}`;
}

async function showPreview(asset) {
  try {
    const response = await fetch(`/api/image?id=${encodeURIComponent(asset.id)}`);
    if (!response.ok) throw new Error(await response.text());
    const url = URL.createObjectURL(await response.blob());
    if (previewUrl) URL.revokeObjectURL(previewUrl);
    previewUrl = url;
    previewImage.src = url;
    previewImage.alt = asset.name;
    previewLabel.textContent = `${asset.name} · ${asset.content_type} · ${formatSize(asset.size)}`;
    preview.showModal();
  } catch (error) {
    statusLabel.textContent = `Could not load ${asset.name}: ${error.message}`;
  }
}

function render() {
  const query = filterInput.value.trim().toLocaleLowerCase();
  const visible = assets.filter(asset => asset.name.toLocaleLowerCase().includes(query));
  gallery.replaceChildren();
  for (const asset of visible) {
    const card = document.createElement("button");
    card.className = "card";
    card.type = "button";
    card.addEventListener("click", () => showPreview(asset));

    const image = document.createElement("img");
    image.alt = "";
    image.loading = "lazy";
    image.src = `/api/image?id=${encodeURIComponent(asset.id)}`;
    image.addEventListener("error", () => {
      image.replaceWith(Object.assign(document.createElement("span"), {
        className: "image-placeholder",
        textContent: "Preview unavailable"
      }));
    }, { once: true });

    const details = document.createElement("span");
    details.className = "details";
    details.innerHTML = `<strong></strong><small></small>`;
    details.querySelector("strong").textContent = asset.name;
    details.querySelector("small").textContent = `${asset.content_type} · ${formatSize(asset.size)}`;
    card.append(image, details);
    gallery.append(card);
  }
  statusLabel.textContent = `${visible.length} of ${assets.length} images`;
}

async function refresh() {
  const id = ++refreshId;
  statusLabel.textContent = "Reading image catalog…";
  try {
    const catalog = await rpc("assets.list", null);
    if (id !== refreshId) return;
    rootLabel.textContent = catalog.root;
    assets = catalog.assets;
    render();
  } catch (error) {
    if (id !== refreshId) return;
    statusLabel.textContent = `Could not read catalog: ${error.message}`;
  }
}

document.querySelector("#open-folder").addEventListener("click", async () => {
  try {
    await rpc("assets.choose_directory", null);
  } catch (error) {
    statusLabel.textContent = `Could not open folder dialog: ${error.message}`;
  }
});
document.querySelector("#refresh").addEventListener("click", refresh);
filterInput.addEventListener("input", render);
window.__ocaml_ipc.on("assets.changed", refresh);
window.__ocaml_ipc.on("assets.error", message => {
  statusLabel.textContent = `Could not open folder: ${message}`;
});
preview.addEventListener("close", () => {
  previewImage.removeAttribute("src");
  if (previewUrl) URL.revokeObjectURL(previewUrl);
  previewUrl = null;
});
window.addEventListener("pagehide", () => {
  if (previewUrl) URL.revokeObjectURL(previewUrl);
});
refresh();
