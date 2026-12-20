addEventListener("pagereveal", (event) => {
  const transition = event.viewTransition;
  if (!transition) return;
  const press = () => {
    transition.skipTransition();
    addEventListener(
      "click",
      (click) => {
        if (click.target !== document.documentElement) return;
        const target = document.elementFromPoint(click.clientX, click.clientY);
        if (!target || target === document.documentElement) return;
        click.stopImmediatePropagation();
        target.dispatchEvent(new MouseEvent("click", click));
      },
      { capture: true, once: true },
    );
  };
  addEventListener("pointerdown", press, { capture: true, once: true });
  transition.finished.finally(() =>
    removeEventListener("pointerdown", press, { capture: true }),
  );
});
