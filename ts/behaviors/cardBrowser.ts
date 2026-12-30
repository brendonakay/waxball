// "card-browser" behavior: sort and filter a card grid from its toolbar.
//
// Each sort option's value names a `data-sort-<value>` attribute on the items;
// its `data-dir` is the best-first default and `data-kind` picks the direction
// labels. Picking a stat resets to that default and the direction button
// reverses it. Items missing the attribute always sort last. The optional
// filter select shows "all" items or those whose `data-role` matches. The
// server renders the first option's default order (View.CardBrowser). Items
// swapped in later (Store moves) take the current sort and filter.

import { qsa } from "../lib/dom";

type Dir = "asc" | "desc";

// Mirrors dirLabel in View.CardBrowser.
const dirLabel = (kind: string | null, dir: Dir): string =>
  kind === "alpha" ? (dir === "asc" ? "A → Z" : "Z → A") : dir === "asc" ? "Low → High" : "High → Low";

export const cardBrowser = (root: HTMLElement): void => {
  const sort = root.querySelector<HTMLSelectElement>(".card-browser-sort");
  const dirButton = root.querySelector<HTMLButtonElement>(".card-browser-dir");
  const filter = root.querySelector<HTMLSelectElement>(".card-browser-filter");
  const grid = root.querySelector<HTMLElement>(".card-browser-grid");
  if (!grid) return;
  const items = (): HTMLElement[] => qsa<HTMLElement>(":scope > .card-browser-item", grid);
  const defaultDir = (): Dir => (sort?.selectedOptions[0]?.getAttribute("data-dir") === "desc" ? "desc" : "asc");
  let dir: Dir = defaultDir();

  const applyFilter = (): void => {
    const role = filter?.value ?? "all";
    for (const item of items()) item.hidden = role !== "all" && item.dataset.role !== role;
  };

  const apply = (): void => {
    const option = sort?.selectedOptions[0];
    if (!option) return;
    if (dirButton) dirButton.textContent = dirLabel(option.getAttribute("data-kind"), dir);
    const attr = `data-sort-${option.value}`;
    const sign = dir === "desc" ? -1 : 1;
    const compare = (a: HTMLElement, b: HTMLElement): number => {
      const x = a.getAttribute(attr);
      const y = b.getAttribute(attr);
      if (x === null || y === null) return x === y ? 0 : x === null ? 1 : -1;
      const nx = Number(x);
      const ny = Number(y);
      const byValue = Number.isFinite(nx) && Number.isFinite(ny) ? nx - ny : x.localeCompare(y);
      return sign * byValue;
    };
    grid.append(...items().sort(compare));
  };

  sort?.addEventListener("change", () => {
    dir = defaultDir();
    apply();
  });

  dirButton?.addEventListener("click", () => {
    dir = dir === "asc" ? "desc" : "asc";
    apply();
  });

  filter?.addEventListener("change", applyFilter);

  // Sorting re-appends existing items, so only react to items not seen before.
  const seen = new WeakSet<Node>(items());
  new MutationObserver((records) => {
    const added = records.flatMap((r) => Array.from(r.addedNodes)).filter((n) => !seen.has(n));
    if (added.length === 0) return;
    for (const n of added) seen.add(n);
    apply();
    applyFilter();
  }).observe(grid, { childList: true });
};
