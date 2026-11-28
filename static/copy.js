document.addEventListener("click", (event) => {
  const button = event.target.closest("[data-copy-from]");
  if (!button) return;
  const field = document.getElementById(button.dataset.copyFrom);
  navigator.clipboard.writeText(field.value).then(() => {
    button.textContent = "Copied";
  });
});
