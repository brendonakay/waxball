// "lineup-builder" behavior — build the account's league team from cards.
//
// The team page (View.Team) renders the user's collection as
// `.ng-card` tiles tagged with data-player-id / -type / -name, plus a batting
// order `<ol id="ng-lineup">`, a pitcher slot, two hidden inputs and a submit
// button. Clicking a batter card adds/removes it from the batting order (max 9);
// clicking a pitcher card fills the single pitcher slot. The order is drag-
// reorderable via SortableJS. We keep the hidden `order` (comma-separated batter
// ids, in batting order) and `pitcher` inputs in sync and only enable submit
// once exactly 9 batters and a pitcher are chosen. The server reads those fields.
// The hidden inputs arrive holding the saved team, which is restored on load.

import Sortable from "sortablejs";
import { qsa } from "../lib/dom";

const MAX_BATTERS = 9;

export const lineupBuilder = (root: HTMLElement): void => {
  const lineup = root.querySelector<HTMLOListElement>("#ng-lineup");
  const pitcherSlot = root.querySelector<HTMLElement>("#ng-pitcher-slot");
  const orderInput = root.querySelector<HTMLInputElement>("#ng-order");
  const pitcherInput = root.querySelector<HTMLInputElement>("#ng-pitcher");
  const submit = root.querySelector<HTMLButtonElement>("#ng-submit");
  const lineupEmpty = root.querySelector<HTMLElement>(".ng-lineup-empty");
  if (!lineup || !pitcherSlot || !orderInput || !pitcherInput || !submit) return;

  let pitcherId: string | null = null;
  const savedOrder = orderInput.value.split(",").filter(Boolean);
  const savedPitcher = pitcherInput.value;

  const cardById = (id: string): HTMLElement | null =>
    root.querySelector<HTMLElement>(`.ng-card[data-player-id="${id}"]`);

  const batterItems = (): HTMLElement[] =>
    qsa<HTMLElement>("li[data-player-id]", lineup);

  const sync = (): void => {
    const items = batterItems();
    items.forEach((li, i) => {
      const num = li.querySelector(".ng-li-num");
      if (num) num.textContent = String(i + 1);
    });
    orderInput.value = items
      .map((li) => li.getAttribute("data-player-id") ?? "")
      .join(",");
    pitcherInput.value = pitcherId ?? "";
    if (lineupEmpty) lineupEmpty.style.display = items.length ? "none" : "";
    submit.disabled = !(items.length === MAX_BATTERS && pitcherId !== null);
  };

  const removeBatter = (id: string): void => {
    lineup.querySelector(`li[data-player-id="${id}"]`)?.remove();
    cardById(id)?.classList.remove("ng-selected");
    sync();
  };

  const addBatter = (id: string, name: string): void => {
    if (batterItems().length >= MAX_BATTERS) return;
    const li = document.createElement("li");
    li.className = "ng-li";
    li.setAttribute("data-player-id", id);

    const num = document.createElement("span");
    num.className = "ng-li-num";
    const label = document.createElement("span");
    label.className = "ng-li-name";
    label.textContent = name;
    const remove = document.createElement("button");
    remove.type = "button";
    remove.className = "ng-li-remove";
    remove.textContent = "✕";
    remove.addEventListener("click", () => removeBatter(id));

    li.append(num, label, remove);
    lineup.appendChild(li);
    cardById(id)?.classList.add("ng-selected");
    sync();
  };

  const clearPitcher = (): void => {
    if (pitcherId) cardById(pitcherId)?.classList.remove("ng-selected");
    pitcherId = null;
    pitcherSlot.replaceChildren();
    const empty = document.createElement("span");
    empty.className = "ng-pitcher-empty";
    empty.textContent = "No pitcher selected.";
    pitcherSlot.appendChild(empty);
    sync();
  };

  const setPitcher = (id: string, name: string): void => {
    if (pitcherId === id) {
      clearPitcher();
      return;
    }
    if (pitcherId) cardById(pitcherId)?.classList.remove("ng-selected");
    pitcherId = id;
    pitcherSlot.replaceChildren();

    const chip = document.createElement("div");
    chip.className = "ng-pitcher-chip";
    const label = document.createElement("span");
    label.className = "ng-li-name";
    label.textContent = name;
    const remove = document.createElement("button");
    remove.type = "button";
    remove.className = "ng-li-remove";
    remove.textContent = "✕";
    remove.addEventListener("click", () => clearPitcher());

    chip.append(label, remove);
    pitcherSlot.appendChild(chip);
    cardById(id)?.classList.add("ng-selected");
    sync();
  };

  for (const card of qsa<HTMLElement>(".ng-card", root)) {
    card.addEventListener("click", () => {
      const id = card.getAttribute("data-player-id");
      if (!id) return;
      const name = card.getAttribute("data-player-name") ?? "";
      if (card.getAttribute("data-player-type") === "pitcher") {
        setPitcher(id, name);
      } else if (card.classList.contains("ng-selected")) {
        removeBatter(id);
      } else {
        addBatter(id, name);
      }
    });
  }

  // Drag to reorder the batting order; the remove button is excluded from drags
  // (preventOnFilter false so its click still fires).
  Sortable.create(lineup, {
    animation: 150,
    filter: ".ng-li-remove",
    preventOnFilter: false,
    onEnd: sync,
  });

  const savedName = (id: string): string | null =>
    cardById(id)?.getAttribute("data-player-name") ?? null;

  for (const id of savedOrder) {
    const name = savedName(id);
    if (name !== null) addBatter(id, name);
  }
  const pitcherName = savedName(savedPitcher);
  if (savedPitcher && pitcherName !== null) setPitcher(savedPitcher, pitcherName);

  sync();
};
