for (const form of document.querySelectorAll("form[data-search]")) {
  const input = form.querySelector('input[type="search"]');
  let timer;
  let latest = 0;
  const refresh = async () => {
    const url = new URL(form.action, location.href);
    url.search = new URLSearchParams(new FormData(form)).toString();
    const asked = ++latest;
    const response = await fetch(url, { headers: { Accept: "text/html" } });
    if (!response.ok || asked !== latest) return;
    const page = new DOMParser().parseFromString(await response.text(), "text/html");
    const fresh = page.getElementById(form.dataset.search);
    const here = document.getElementById(form.dataset.search);
    if (fresh && here) here.replaceWith(fresh);
    history.replaceState(null, "", url);
  };
  form.addEventListener("submit", (event) => {
    event.preventDefault();
    clearTimeout(timer);
    refresh();
  });
  input.addEventListener("input", () => {
    clearTimeout(timer);
    timer = setTimeout(refresh, 250);
  });
}
