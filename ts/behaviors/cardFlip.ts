// "card-flip" behavior: tap, click, Enter or Space toggles a collection card.
//
// Hover devices flip on :hover in CSS; `.is-flipped` only shows on touch.
//
//   <div class="pc-card-flip" data-behavior="card-flip" tabindex="0"> ... </div>

const toggle = (card: HTMLElement): void => {
  const flipped = card.classList.toggle("is-flipped");
  card.setAttribute("aria-pressed", String(flipped));
};

const isActivationKey = (event: KeyboardEvent): boolean =>
  event.key === "Enter" || event.key === " ";

export const cardFlip = (card: HTMLElement): void => {
  card.addEventListener("click", () => toggle(card));
  card.addEventListener("keydown", (event: KeyboardEvent) => {
    if (!isActivationKey(event)) return;
    event.preventDefault();
    toggle(card);
  });
};
