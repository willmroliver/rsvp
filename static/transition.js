const interactive = "a, button, input, label, select, summary, textarea";

addEventListener("pagereveal", (event) => {
  const transition = event.viewTransition;
  if (!transition) return;
  const forward = (click) => {
    if (click.target.closest(interactive)) return;
    const target = document
      .elementFromPoint(click.clientX, click.clientY)
      ?.closest(interactive);
    if (!target) return;
    click.stopImmediatePropagation();
    target.dispatchEvent(new MouseEvent("click", click));
  };
  const press = (down) => {
    if (down.target.closest(interactive)) return;
    transition.skipTransition();
    addEventListener("click", forward, { capture: true, once: true });
  };
  addEventListener("pointerdown", press, { capture: true });
  transition.finished.finally(() =>
    removeEventListener("pointerdown", press, { capture: true }),
  );
});
