import Shuffle from "shufflejs";

const INSTANCE_KEY = "__shufflecards";
const ITEM_SELECTOR = ".element-item";

/**
 * Read a JSON attribute safely.
 * @param {Element} el
 * @param {string} name
 * @param {*} fallback
 */
function readJSONAttr(el, name, fallback) {
  const raw = el.getAttribute(name);
  if (raw === null || raw === "") return fallback;
  try {
    return JSON.parse(raw);
  } catch (e) {
    return fallback;
  }
}

function asArray(x) {
  if (x === null || x === undefined) return [];
  return Array.isArray(x) ? x : [x];
}

/**
 * Value used to sort a card for a given key (null when missing).
 * Keys declared as numeric in `data-sc-isnum` are parsed as numbers.
 */
export function sortValue(element, key) {
  if (key === "id") return element.id || null;
  const raw = element.getAttribute("data-" + key);
  if (raw === null) return null;
  const numKeys = readJSONAttr(element, "data-sc-isnum", []);
  if (asArray(numKeys).indexOf(key) >= 0) {
    const num = parseFloat(raw);
    return Number.isNaN(num) ? null : num;
  }
  return raw;
}

function compareValues(a, b) {
  if (a === b) return 0;
  // missing values always go last
  if (a === null) return 1;
  if (b === null) return -1;
  if (typeof a === "number" && typeof b === "number") return a - b;
  return String(a) < String(b) ? -1 : 1;
}

/**
 * Comparison function for Shuffle's `sort({compare})`.
 * Cards with a `data-exclude-sort` attribute stay first, in their initial order.
 */
export function makeComparator(keys, decreasing, randomKeys) {
  keys = asArray(keys);
  const sign = decreasing ? -1 : 1;
  return function (itemA, itemB) {
    const a = itemA.element;
    const b = itemB.element;
    const exA = a.hasAttribute("data-exclude-sort");
    const exB = b.hasAttribute("data-exclude-sort");
    if (exA || exB) {
      if (exA && exB) return itemA.defaultOrder - itemB.defaultOrder;
      return exA ? -1 : 1;
    }
    if (randomKeys) {
      return randomKeys.get(a) - randomKeys.get(b);
    }
    for (let i = 0; i < keys.length; i++) {
      const va = sortValue(a, keys[i]);
      const vb = sortValue(b, keys[i]);
      if (va === null || vb === null) {
        const res = compareValues(va, vb); // missing last, whatever the order
        if (res !== 0) return res;
        continue;
      }
      const res = compareValues(va, vb);
      if (res !== 0) return sign * res;
    }
    return itemA.defaultOrder - itemB.defaultOrder;
  };
}

function parseOptions(container) {
  const config = container.querySelector(
    'script[type="application/json"][data-for="' + container.id + '"]'
  );
  if (!config) return {};
  let options = {};
  try {
    options = JSON.parse(config.textContent) || {};
  } catch (e) {
    return {};
  }
  const evals = readJSONAttr(config, "data-eval", []);
  asArray(evals).forEach(function (key) {
    if (typeof options[key] === "string") {
      // Options given with I() in R are JavaScript code (e.g. a function)
      options[key] = new Function("return (" + options[key] + ");")();
    }
  });
  return options;
}

export class ShuffleCards {
  /**
   * @param {HTMLElement} element Container of the cards.
   * @param {object} options Options passed to Shuffle.
   */
  constructor(element, options) {
    options = Object.assign({}, options || {});
    this.element = element;
    this.id = element.id;
    this.sortState = null;
    this.changeCallbacks = [];

    if (!options.sizer) {
      const sizer = document.getElementById(this.id + "-sizer");
      if (sizer) options.sizer = sizer;
    }
    options.itemSelector = ITEM_SELECTOR;

    this.shuffle = new Shuffle(element, options);

    this._onLayout = this._onLayout.bind(this);
    this.shuffle.on(Shuffle.EventType.LAYOUT, this._onLayout);
    this.shuffle.on(Shuffle.EventType.REMOVED, function (data) {
      // unbind Shiny inputs/outputs contained in removed cards
      if (window.Shiny && typeof window.Shiny.unbindAll === "function" && data && data.collection) {
        data.collection.forEach(function (el) {
          window.Shiny.unbindAll(el, true);
        });
      }
      this._onLayout();
    }, this);

    this._onClick = this._onClick.bind(this);
    element.addEventListener("click", this._onClick);

    element[INSTANCE_KEY] = this;
    this.updateNoCard();
  }

  /** Get the instance attached to an element (or its id). */
  static get(el) {
    if (typeof el === "string") el = document.getElementById(el);
    return el ? el[INSTANCE_KEY] || null : null;
  }

  /** Get or create the instance of a `shuffle_container()`. */
  static fromContainer(el) {
    const existing = ShuffleCards.get(el);
    if (existing && !existing.destroyed) return existing;
    return new ShuffleCards(el, parseOptions(el));
  }

  // ---- internal events ------------------------------------------------------

  _onLayout() {
    this.updateNoCard();
    this.changeCallbacks.forEach(function (cb) {
      cb();
    });
  }

  _onClick(event) {
    const btn = event.target.closest(".sc-remove");
    if (!btn || !this.element.contains(btn)) return;
    const card = btn.closest(ITEM_SELECTOR);
    if (card && card.parentNode === this.element) {
      this.shuffle.remove([card]);
    }
  }

  onChange(callback) {
    this.changeCallbacks.push(callback);
  }

  offChange() {
    this.changeCallbacks = [];
  }

  updateNoCard() {
    const nocard = document.getElementById(this.id + "-nodata");
    if (!nocard) return;
    nocard.style.display = this.shuffle.visibleItems < 1 ? "block" : "none";
  }

  // ---- actions --------------------------------------------------------------

  sort(by, decreasing) {
    this.sortState = { by: asArray(by), decreasing: !!decreasing, random: false };
    this.shuffle.sort({ compare: makeComparator(by, !!decreasing, null) });
  }

  randomize() {
    const keys = new Map();
    this.shuffle.items.forEach(function (item) {
      keys.set(item.element, Math.random());
    });
    this.sortState = { by: [], decreasing: false, random: true };
    this.shuffle.sort({ compare: makeComparator([], false, keys) });
  }

  /** Re-apply the last (non random) sort, e.g. after cards have been updated. */
  resort() {
    if (this.sortState && !this.sortState.random) {
      this.sort(this.sortState.by, this.sortState.decreasing);
    }
  }

  filterGroups(groups) {
    groups = asArray(groups);
    if (groups.length === 0) {
      this.shuffle.filter(function () {
        return false;
      });
    } else {
      this.shuffle.filter(groups);
    }
  }

  filterCustom(filterBy, filterList) {
    filterList = filterList || {};
    this.shuffle.filter(function (element) {
      const value = element.getAttribute(filterBy);
      return value !== null && filterList[value] === true;
    });
  }

  showAll() {
    this.shuffle.filter(Shuffle.ALL_ITEMS);
  }

  update() {
    this.shuffle.update({ force: true });
  }

  add(ids, attempt) {
    attempt = attempt || 0;
    const self = this;
    const known = new Set(this.shuffle.items.map(function (item) {
      return item.element;
    }));
    const elements = [];
    const missing = [];
    asArray(ids).forEach(function (id) {
      const el = document.getElementById(id);
      if (el === null) missing.push(id);
      else if (!known.has(el)) elements.push(el);
    });
    if (elements.length > 0) {
      this.shuffle.add(elements);
      this.resort();
    }
    // with insertUI(), the card can be rendered after the message is received
    if (missing.length > 0 && attempt < 20) {
      setTimeout(function () {
        self.add(missing, attempt + 1);
      }, 50);
    }
  }

  remove(ids) {
    const self = this;
    const elements = asArray(ids)
      .map(function (id) {
        return document.getElementById(id);
      })
      .filter(function (el) {
        return el !== null && el.parentNode === self.element;
      });
    if (elements.length > 0) this.shuffle.remove(elements);
  }

  updateCard(id, args, title, groups) {
    const card = document.getElementById(id);
    if (!card) return;
    if (args) {
      const numKeys = asArray(readJSONAttr(card, "data-sc-isnum", []));
      Object.keys(args).forEach(function (key) {
        const value = args[key];
        card.setAttribute("data-" + key, value);
        const pos = numKeys.indexOf(key);
        if (typeof value === "number" && pos < 0) numKeys.push(key);
        if (typeof value !== "number" && pos >= 0) numKeys.splice(pos, 1);
      });
      card.setAttribute("data-sc-isnum", JSON.stringify(numKeys));
    }
    if (title !== undefined && title !== null) {
      let titleEl = card.querySelector(".sc-title");
      if (!titleEl) {
        titleEl = document.createElement("h4");
        titleEl.className = "sc-title";
        const closeBtn = card.querySelector(".sc-remove");
        card.insertBefore(titleEl, closeBtn ? closeBtn.nextSibling : card.firstChild);
      }
      titleEl.textContent = title;
    }
    if (groups !== undefined && groups !== null) {
      card.setAttribute("data-groups", JSON.stringify(asArray(groups)));
      // re-apply current filter with new groups
      this.shuffle.filter(this.shuffle.lastFilter);
    }
    this.resort();
  }

  /** Dispatch a message sent from R with `session$sendInputMessage()`. */
  handleMessage(data) {
    switch (data.type) {
      case "sort":
        if (data.random) this.randomize();
        else this.sort(data.sortBy, data.decreasing);
        break;
      case "filter-groups":
        this.filterGroups(data.groups);
        break;
      case "filter-custom":
        this.filterCustom(data.filterBy, data.filterList);
        break;
      case "filter-all":
        this.showAll();
        break;
      case "update":
        this.update();
        break;
      case "add":
        this.add(data.id);
        break;
      case "remove":
        this.remove(data.id);
        break;
      case "update-card":
        this.updateCard(data.id, data.args, data.title, data.groups);
        break;
      default:
        console.warn("shufflecards: unknown message type '" + data.type + "'");
    }
  }

  /** Value sent to Shiny (`input$<shuffleId>`). */
  getState() {
    const lastFilter = this.shuffle.lastFilter;
    return {
      visibleItems: this.shuffle.visibleItems,
      lastSort: this.sortState,
      lastFilter: typeof lastFilter === "function" ? "<custom>" : lastFilter,
      items: this.shuffle.items.map(function (item) {
        return {
          index: item.id,
          isVisible: item.isVisible,
          id: item.element.id || null,
        };
      }),
    };
  }

  destroy() {
    if (this.destroyed) return;
    this.destroyed = true;
    this.element.removeEventListener("click", this._onClick);
    this.changeCallbacks = [];
    this.shuffle.destroy();
    delete this.element[INSTANCE_KEY];
  }
}

/**
 * Sort buttons created with `rmd_group_buttons()` / `arrange_button()`:
 * one delegated listener for the whole document, so it works whatever
 * the order in which buttons and grids are rendered.
 */
export function handleSortButtonClick(event) {
  const button = event.target.closest("[data-sort-by]");
  if (!button) return;
  const group = button.closest("[data-shuffle-target]");
  if (!group) return;
  const instance = ShuffleCards.get(group.getAttribute("data-shuffle-target"));
  if (!instance) return;
  const by = button.getAttribute("data-sort-by");
  if (by === "random") {
    instance.randomize();
  } else {
    instance.sort(
      readJSONAttr(button, "data-sort-keys", [by]),
      button.getAttribute("data-sort-decreasing") === "true"
    );
  }
}

/** Initialize every `shuffle_container()` present in the page (outside Shiny). */
export function initContainers(scope) {
  (scope || document)
    .querySelectorAll(".shuffle-container[data-shufflecards]")
    .forEach(function (el) {
      ShuffleCards.fromContainer(el);
    });
}

export { Shuffle };
