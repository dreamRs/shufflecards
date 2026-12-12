import {
  Shuffle,
  ShuffleCards,
  handleSortButtonClick,
  initContainers,
} from "./shufflecards.js";
import { registerShinyBinding } from "./shiny.js";

// Guard against the script being loaded twice in a page
if (!window.ShuffleCards) {
  window.Shuffle = Shuffle;
  window.ShuffleCards = ShuffleCards;

  document.addEventListener("click", handleSortButtonClick);

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", function () {
      initContainers(document);
    });
  } else {
    initContainers(document);
  }

  if (typeof window.Shiny !== "undefined" && window.Shiny.InputBinding) {
    registerShinyBinding(window.Shiny);
  }
}
