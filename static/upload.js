const pause = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

const send = async (form, input, csrf, file) => {
  const body = new FormData();
  body.append("dream.csrf", csrf);
  body.append(input.name, file);
  for (let attempt = 0; attempt < 4; attempt++) {
    try {
      const response = await fetch(form.action, {
        method: "POST",
        body,
        headers: { Accept: "text/plain" },
      });
      if (response.ok) return true;
      if (response.status < 500) return false;
    } catch {}
    await pause(1000 * 2 ** attempt);
  }
  return false;
};

for (const form of document.querySelectorAll("form[data-uploading]")) {
  form.addEventListener("submit", async (event) => {
    const input = form.querySelector('input[type="file"]');
    const files = [...input.files];
    if (files.length === 0) return;
    event.preventDefault();
    const csrf = form.querySelector('input[name="dream.csrf"]').value;
    const status = form.querySelector("[data-status]");
    const button = form.querySelector('button[type="submit"]');
    const failed = [];
    let sent = 0;
    const show = () => {
      status.textContent = [
        form.dataset.uploading
          .replace("{sent}", sent)
          .replace("{total}", files.length),
        ...failed.map((name) => form.dataset.notUploaded.replace("{name}", name)),
      ].join(" ");
    };
    button.disabled = true;
    show();
    for (const file of files) {
      if (await send(form, input, csrf, file)) sent++;
      else failed.push(file.name);
      show();
    }
    if (failed.length === 0) location.reload();
    else button.disabled = false;
  });
}

for (const zone of document.querySelectorAll("[data-chosen]")) {
  const input = zone.querySelector('input[type="file"]');
  const count = zone.querySelector("[data-count]");
  const show = () => {
    count.textContent = input.files.length
      ? zone.dataset.chosen.replace("{count}", input.files.length)
      : "";
  };
  input.addEventListener("change", show);
  for (const type of ["dragenter", "dragover"])
    zone.addEventListener(type, () => (zone.dataset.dragging = ""));
  for (const type of ["dragleave", "drop"])
    zone.addEventListener(type, () => delete zone.dataset.dragging);
  show();
}
