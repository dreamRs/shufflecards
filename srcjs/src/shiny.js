import { ShuffleCards } from "./shufflecards.js";

/** Register the Shiny input binding for `shuffle_container()`. */
export function registerShinyBinding(Shiny) {
  const $ = window.jQuery;
  const binding = new Shiny.InputBinding();

  $.extend(binding, {
    find: function (scope) {
      return $(scope).find(".shuffle-container[data-shufflecards]");
    },
    initialize: function (el) {
      ShuffleCards.fromContainer(el);
    },
    getId: function (el) {
      return el.id;
    },
    getValue: function (el) {
      return ShuffleCards.fromContainer(el).getState();
    },
    setValue: function (el, value) {},
    subscribe: function (el, callback) {
      ShuffleCards.fromContainer(el).onChange(function () {
        callback();
      });
    },
    unsubscribe: function (el) {
      const instance = ShuffleCards.get(el);
      if (!instance) return;
      instance.offChange();
      // element removed from the page (renderUI, removeUI): free resources
      setTimeout(function () {
        if (!el.isConnected) instance.destroy();
      }, 0);
    },
    receiveMessage: function (el, data) {
      ShuffleCards.fromContainer(el).handleMessage(data);
    },
  });

  Shiny.inputBindings.register(binding, "shufflecards.shuffle");
}
