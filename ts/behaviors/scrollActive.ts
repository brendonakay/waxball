// "scroll-active" behavior — keep the game log in step with the board.
//
// Stepping the game viewer swaps only the board (#game-board), so the log keeps
// its DOM and scroll position. Each swapped-in board carries its `data-step`;
// this marks the matching log entry active and scrolls it into view *within the
// log container only*. `scrollIntoView` is avoided because it also scrolls the
// page, which jumps the phone layout down to the log on every step.
//
//   <div id="game-board" data-behavior="scroll-active" data-step="12"> ... </div>

import { qsa } from "../lib/dom";

const keepInView = (container: HTMLElement, el: HTMLElement): void => {
  const sticky = container.querySelector<HTMLElement>(".log-inning-sep")?.offsetHeight ?? 0;
  const box = container.getBoundingClientRect();
  const row = el.getBoundingClientRect();
  if (row.top < box.top + sticky) {
    container.scrollTop -= box.top + sticky - row.top;
  } else if (row.bottom > box.bottom) {
    container.scrollTop += row.bottom - box.bottom;
  }
};

export const scrollActive = (board: HTMLElement): void => {
  const step = board.dataset.step;
  const log = document.querySelector<HTMLElement>("#game-viewer .log-entries");
  if (step === undefined || !log) return;

  for (const entry of qsa(".log-entry.active", log)) entry.classList.remove("active");
  const active = log.querySelector<HTMLElement>(`.log-entry[data-step="${step}"]`);
  if (!active) return;
  active.classList.add("active");
  keepInView(log, active);
};
