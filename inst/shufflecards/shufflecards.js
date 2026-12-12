/*!
 * shufflecards JavaScript bindings - https://github.com/dreamRs/shufflecards
 * Bundles Shuffle.js v7.1.0 (MIT, Glen Cheney) - https://github.com/glen-cheney/Shuffle
 * Sources: srcjs/ in the package repository. Built with esbuild.
 */
(() => {
  var __defProp = Object.defineProperty;
  var __typeError = (msg) => {
    throw TypeError(msg);
  };
  var __defNormalProp = (obj, key, value) => key in obj ? __defProp(obj, key, { enumerable: true, configurable: true, writable: true, value }) : obj[key] = value;
  var __publicField = (obj, key, value) => __defNormalProp(obj, typeof key !== "symbol" ? key + "" : key, value);
  var __accessCheck = (obj, member, msg) => member.has(obj) || __typeError("Cannot " + msg);
  var __privateGet = (obj, member, getter) => (__accessCheck(obj, member, "read from private field"), getter ? getter.call(obj) : member.get(obj));
  var __privateAdd = (obj, member, value) => member.has(obj) ? __typeError("Cannot add the same private member more than once") : member instanceof WeakSet ? member.add(obj) : member.set(obj, value);
  var __privateSet = (obj, member, value, setter) => (__accessCheck(obj, member, "write to private field"), setter ? setter.call(obj, value) : member.set(obj, value), value);
  var __privateMethod = (obj, member, method) => (__accessCheck(obj, member, "access private method"), method);

  // node_modules/shufflejs/dist/shuffle.mjs
  var TinyEmitter = class {
    constructor() {
      __publicField(this, "handlers");
    }
    on(event, callback, ctx) {
      const handlers = this.handlers ?? (this.handlers = {});
      (handlers[event] || (handlers[event] = [])).push({
        fn: callback,
        ctx
      });
      return this;
    }
    once(event, callback, ctx) {
      const self = this;
      function listener() {
        self.off(event, listener);
        callback.apply(ctx, arguments);
      }
      listener.onceCb = callback;
      return this.on(event, listener, ctx);
    }
    emit(event, ...args) {
      const data = args;
      const evtArr = [...(this.handlers ?? (this.handlers = {}))[event] || []];
      let i = 0;
      const len = evtArr.length;
      for (; i < len; i += 1) evtArr[i].fn.apply(evtArr[i].ctx, data);
      return this;
    }
    off(event, callback) {
      const handlers = this.handlers ?? (this.handlers = {});
      const evts = handlers[event];
      const liveEvents = [];
      if (evts && callback) {
        for (let i = 0, len = evts.length; i < len; i += 1) if (evts[i].fn !== callback && evts[i].fn.onceCb !== callback) liveEvents.push(evts[i]);
      }
      if (liveEvents.length > 0) handlers[event] = liveEvents;
      else delete handlers[event];
      return this;
    }
  };
  function noop() {
  }
  function parallel(fns, context, callback) {
    if (!callback) {
      if (typeof context === "function") {
        callback = context;
        context = null;
      } else callback = noop;
    }
    let pending = fns && fns.length;
    if (!pending) {
      callback(null, []);
      return;
    }
    let finished = false;
    const results = new Array(pending);
    function maybeDone(i) {
      return function onDoneCheck(err, result) {
        if (finished) return;
        if (err) {
          callback(err, results);
          finished = true;
          return;
        }
        results[i] = result;
        if (!--pending) callback(null, results);
      };
    }
    for (let i = 0, len = fns.length; i < len; i++) fns[i].call(context, maybeDone(i));
  }
  function skipTransitions(elements, callback) {
    const zero = "0ms";
    const data = elements.map((element) => {
      const { style } = element;
      const duration = style.transitionDuration;
      const delay = style.transitionDelay;
      style.transitionDuration = zero;
      style.transitionDelay = zero;
      return {
        duration,
        delay
      };
    });
    callback();
    elements[0].offsetWidth;
    for (let i = 0; i < elements.length; i += 1) {
      elements[i].style.transitionDuration = data[i].duration;
      elements[i].style.transitionDelay = data[i].delay;
    }
  }
  function styleImmediately(objects) {
    if (objects.length > 0) skipTransitions(objects.map((obj) => obj.item.element), () => {
      for (const obj of objects) {
        obj.item.applyCss(obj.styles);
        obj.callback();
      }
    });
  }
  function arrayUnique(items) {
    return [...new Set(items)];
  }
  var DEFAULT_NUMBER = 0;
  function getNumber(value) {
    return Number.parseFloat(String(value)) || DEFAULT_NUMBER;
  }
  var EXPECTED_WIDTH = 10;
  var computedElementSize = null;
  function testComputedSize() {
    if (computedElementSize !== null) return computedElementSize;
    const element = document.body || document.documentElement;
    const div = document.createElement("div");
    div.style.cssText = "width:10px;padding:2px;box-sizing:border-box;";
    element.append(div);
    const { width } = globalThis.getComputedStyle(div, null);
    computedElementSize = Math.round(getNumber(width)) === EXPECTED_WIDTH;
    div.remove();
    return computedElementSize;
  }
  function getNumberStyle(element, style, styles = globalThis.getComputedStyle(element, null)) {
    let value = getNumber(styles[style]);
    if (!testComputedSize() && style === "width") value += getNumber(styles.paddingLeft) + getNumber(styles.paddingRight) + getNumber(styles.borderLeftWidth) + getNumber(styles.borderRightWidth);
    else if (!testComputedSize() && style === "height") value += getNumber(styles.paddingTop) + getNumber(styles.paddingBottom) + getNumber(styles.borderTopWidth) + getNumber(styles.borderBottomWidth);
    return value;
  }
  function getSize(element, includeMargins = false) {
    const styles = globalThis.getComputedStyle(element, null);
    let width = getNumberStyle(element, "width", styles);
    let height = getNumberStyle(element, "height", styles);
    if (includeMargins) {
      const marginLeft = getNumberStyle(element, "marginLeft", styles);
      const marginRight = getNumberStyle(element, "marginRight", styles);
      const marginTop = getNumberStyle(element, "marginTop", styles);
      const marginBottom = getNumberStyle(element, "marginBottom", styles);
      width += marginLeft + marginRight;
      height += marginTop + marginBottom;
    }
    return {
      width,
      height
    };
  }
  var Point = class {
    /**
    * Represents a coordinate pair.
    * @param x X coordinate.
    * @param y Y coordinate.
    */
    constructor(x, y) {
      __publicField(this, "x");
      __publicField(this, "y");
      this.x = getNumber(x);
      this.y = getNumber(y);
    }
    /**
    * Whether two points are equal.
    * @param pointA Point A.
    * @param pointB Point B.
    * @return Whether the points are equal.
    */
    static equals(pointA, pointB) {
      return pointA.x === pointB.x && pointA.y === pointB.y;
    }
  };
  var Rect = class {
    /**
    * Class for representing rectangular regions.
    * https://github.com/google/closure-library/blob/master/closure/goog/math/rect.js
    * @param x Left.
    * @param y Top.
    * @param width Width.
    * @param height Height.
    * @param id Identifier.
    */
    constructor(x, y, width, height, id2) {
      __publicField(this, "id");
      __publicField(this, "left");
      __publicField(this, "top");
      __publicField(this, "width");
      __publicField(this, "height");
      this.id = id2;
      this.left = x;
      this.top = y;
      this.width = width;
      this.height = height;
    }
    /**
    * Returns whether two rectangles intersect.
    * @param rectA A rectangle.
    * @param rectB A rectangle.
    * @return Whether a and b intersect.
    */
    static intersects(rectA, rectB) {
      return rectA.left < rectB.left + rectB.width && rectB.left < rectA.left + rectA.width && rectA.top < rectB.top + rectB.height && rectB.top < rectA.top + rectA.height;
    }
  };
  var Classes = {
    BASE: "shuffle",
    SHUFFLE_ITEM: "shuffle-item",
    VISIBLE: "shuffle-item--visible",
    HIDDEN: "shuffle-item--hidden"
  };
  var FILTER_ATTRIBUTE_KEY = "groups";
  var FilterMode = {
    ANY: "any",
    ALL: "all"
  };
  var EventType = {
    LAYOUT: "shuffle:layout",
    REMOVED: "shuffle:removed"
  };
  var id$1 = 0;
  var _a;
  var ShuffleItem = (_a = class {
    constructor(element, isRTL) {
      __publicField(this, "id");
      __publicField(this, "element");
      __publicField(this, "isRTL");
      __publicField(this, "isVisible");
      __publicField(this, "isHidden");
      __publicField(this, "scale", 1);
      __publicField(this, "point", new Point());
      id$1 += 1;
      this.id = id$1;
      this.element = element;
      this.isRTL = Boolean(isRTL);
      this.isVisible = true;
      this.isHidden = false;
    }
    show() {
      this.isVisible = true;
      this.element.classList.remove(Classes.HIDDEN);
      this.element.classList.add(Classes.VISIBLE);
      this.element.removeAttribute("aria-hidden");
    }
    hide() {
      this.isVisible = false;
      this.element.classList.remove(Classes.VISIBLE);
      this.element.classList.add(Classes.HIDDEN);
      this.element.setAttribute("aria-hidden", "true");
    }
    init() {
      this.addClasses([Classes.SHUFFLE_ITEM, Classes.VISIBLE]);
      this.applyCss(_a.Css.INITIAL);
      this.applyCss(this.isRTL ? _a.Css.DIRECTION.rtl : _a.Css.DIRECTION.ltr);
      this.scale = _a.Scale.VISIBLE;
      this.point = new Point();
    }
    addClasses(classes) {
      for (const className of classes) this.element.classList.add(className);
    }
    removeClasses(classes) {
      for (const className of classes) this.element.classList.remove(className);
    }
    applyCss(obj) {
      for (const [key, value] of Object.entries(obj)) this.element.style[key] = String(value);
    }
    dispose() {
      this.removeClasses([
        Classes.HIDDEN,
        Classes.VISIBLE,
        Classes.SHUFFLE_ITEM
      ]);
      this.element.removeAttribute("style");
      this.element = null;
    }
  }, __publicField(_a, "Css", {
    INITIAL: {
      position: "absolute",
      top: 0,
      visibility: "visible",
      willChange: "transform"
    },
    DIRECTION: {
      ltr: { left: 0 },
      rtl: { right: 0 }
    },
    VISIBLE: {
      before: {
        opacity: 1,
        visibility: "visible"
      },
      after: { transitionDelay: "" }
    },
    HIDDEN: {
      before: { opacity: 0 },
      after: {
        visibility: "hidden",
        transitionDelay: ""
      }
    }
  }), __publicField(_a, "Scale", {
    VISIBLE: 1,
    HIDDEN: 1e-3
  }), _a);
  function toggleFilterClasses({ visible, hidden }) {
    for (const item of visible) item.show();
    for (const item of hidden) item.hide();
  }
  function initItems(items) {
    for (const item of items) item.init();
  }
  function disposeItems(items) {
    for (const item of items) item.dispose();
  }
  function applyHiddenState(item) {
    item.scale = ShuffleItem.Scale.HIDDEN;
    item.isHidden = true;
    item.applyCss(ShuffleItem.Css.HIDDEN.before);
    item.applyCss(ShuffleItem.Css.HIDDEN.after);
  }
  var DEFAULT_OPTIONS = {
    group: "all",
    speed: 250,
    easing: "cubic-bezier(0.4, 0.0, 0.2, 1)",
    itemSelector: "*",
    sizer: null,
    gutterWidth: 0,
    columnWidth: 0,
    delimiter: null,
    buffer: 0,
    columnThreshold: 0.01,
    initialSort: null,
    staggerAmount: 15,
    staggerAmountMax: 150,
    useTransforms: true,
    filterMode: FilterMode.ANY,
    isCentered: false,
    isRTL: false,
    roundTransforms: true
  };
  function matchesGroups(groups, category, mode) {
    function testCategory(categoryName) {
      return groups.includes(categoryName);
    }
    if (Array.isArray(category)) {
      if (mode === FilterMode.ANY) return category.some(testCategory);
      return category.every(testCategory);
    }
    return groups.includes(category);
  }
  function matchesFilter(groups, category, options) {
    if (typeof category === "function") return category.call(options.element, options.element, options.instance);
    return matchesGroups(groups, category, options.filterMode);
  }
  function randomize(array) {
    let count = array.length;
    while (count) {
      count -= 1;
      const index = Math.floor(Math.random() * (count + 1));
      const temp = array[index];
      array[index] = array[count];
      array[count] = temp;
    }
    return array;
  }
  var defaults = {
    reverse: false,
    by: null,
    compare: null,
    randomize: false,
    key: "element"
  };
  function sorter(arr, options) {
    if (!Array.isArray(arr)) return [];
    const opts = {
      ...defaults,
      ...options
    };
    const original = [...arr];
    let revert = false;
    if (arr.length === 0) return [];
    if (opts.randomize) return randomize(arr);
    if (typeof opts.by === "function") {
      const sortBy = opts.by;
      const key = opts.key;
      arr.sort((itemA, itemB) => {
        if (revert) return 0;
        const itemAValue = itemA[key];
        const itemBValue = itemB[key];
        const valA = sortBy(itemAValue);
        const valB = sortBy(itemBValue);
        if (valA === void 0 && valB === void 0) {
          revert = true;
          return 0;
        }
        if (valA < valB || valA === "sortFirst" || valB === "sortLast") return -1;
        if (valA > valB || valA === "sortLast" || valB === "sortFirst") return 1;
        return 0;
      });
    } else if (typeof opts.compare === "function") arr.sort(opts.compare);
    if (revert) return original;
    if (opts.reverse) arr.reverse();
    return arr;
  }
  function resolveElementOption(option, root) {
    if (typeof option === "string") return (root ?? document).querySelector(option);
    if (option && "nodeType" in option && option.nodeType && option.nodeType === 1) return option;
    if (option && "jquery" in option) return option[0] ?? null;
    return null;
  }
  var _transitions, _count, _TransitionManager_instances, uniqueId_fn, _a2;
  var TransitionManager = (_a2 = class {
    constructor() {
      __privateAdd(this, _TransitionManager_instances);
      __privateAdd(this, _transitions, /* @__PURE__ */ new Map());
      __privateAdd(this, _count, 0);
    }
    waitForTransition(element, callback) {
      const id2 = __privateMethod(this, _TransitionManager_instances, uniqueId_fn).call(this);
      const listener = (event) => {
        if (event.currentTarget === event.target) {
          this.cancelTransition(id2);
          callback(event);
        }
      };
      element.addEventListener("transitionend", listener);
      __privateGet(this, _transitions).set(id2, {
        element,
        listener
      });
      return id2;
    }
    cancelTransition(id2) {
      const entry = __privateGet(this, _transitions).get(id2);
      if (entry) {
        entry.element.removeEventListener("transitionend", entry.listener);
        __privateGet(this, _transitions).delete(id2);
        return true;
      }
      return false;
    }
    cancelAll() {
      for (const id2 of __privateGet(this, _transitions).keys()) this.cancelTransition(id2);
    }
  }, _transitions = new WeakMap(), _count = new WeakMap(), _TransitionManager_instances = new WeakSet(), uniqueId_fn = function() {
    __privateSet(this, _count, __privateGet(this, _count) + 1);
    return `transitionend${__privateGet(this, _count)}`;
  }, _a2);
  function createTransitionManager() {
    return new TransitionManager();
  }
  function getColumnSpan(itemWidth, columnWidth, columns, threshold) {
    let columnSpan = itemWidth / columnWidth;
    if (Math.abs(Math.round(columnSpan) - columnSpan) < threshold) columnSpan = Math.round(columnSpan);
    return Math.min(Math.ceil(columnSpan), columns);
  }
  function getAvailablePositions(positions, columnSpan, columns) {
    if (columnSpan === 1) return positions;
    const available = [];
    for (let i = 0; i <= columns - columnSpan; i += 1) available.push(Math.max(...positions.slice(i, i + columnSpan)));
    return available;
  }
  function getShortColumn(positions, buffer) {
    const minPosition = Math.min(...positions);
    for (let i = 0, len = positions.length; i < len; i += 1) if (positions[i] >= minPosition - buffer && positions[i] <= minPosition + buffer) return i;
    return 0;
  }
  function getItemPosition({ itemSize, positions, gridSize, total, threshold, buffer }) {
    const span = getColumnSpan(itemSize.width, gridSize, total, threshold);
    const setY = getAvailablePositions(positions, span, total);
    const shortColumnIndex = getShortColumn(setY, buffer);
    const point = new Point(gridSize * shortColumnIndex, setY[shortColumnIndex]);
    const setHeight = setY[shortColumnIndex] + itemSize.height;
    for (let i = 0; i < span; i += 1) positions[shortColumnIndex + i] = setHeight;
    return point;
  }
  function getCenteredPositions(itemRects, containerWidth) {
    const rowMap = {};
    for (const itemRect of itemRects) if (rowMap[itemRect.top] === void 0) rowMap[itemRect.top] = [itemRect];
    else rowMap[itemRect.top].push(itemRect);
    const rects = [];
    const rows = [];
    const centeredRows = [];
    for (const rowRect of Object.values(rowMap)) {
      rows.push(rowRect);
      const lastItem = rowRect.at(-1);
      const end = lastItem.left + lastItem.width;
      const offset = Math.round((containerWidth - end) / 2);
      let finalRects = rowRect;
      let canMove = false;
      if (offset > 0) {
        const newRects = [];
        canMove = rowRect.every((comparisonRect) => {
          const newRect = new Rect(comparisonRect.left + offset, comparisonRect.top, comparisonRect.width, comparisonRect.height, comparisonRect.id);
          const noOverlap = !rects.some((rectangle) => Rect.intersects(newRect, rectangle));
          newRects.push(newRect);
          return noOverlap;
        });
        if (canMove) finalRects = newRects;
      }
      if (!canMove) {
        let intersectingRect;
        if (rowRect.some((itemRect) => rects.some((comparisonRect) => {
          const intersects = Rect.intersects(itemRect, comparisonRect);
          if (intersects) intersectingRect = comparisonRect;
          return intersects;
        }))) {
          const rowIndex = centeredRows.findIndex((items) => items.includes(intersectingRect));
          centeredRows.splice(rowIndex, 1, rows[rowIndex]);
        }
      }
      rects.push(...finalRects);
      centeredRows.push(finalRects);
    }
    return centeredRows.flat().toSorted((rowA, rowB) => rowA.id - rowB.id).map((itemRect) => new Point(itemRect.left, itemRect.top));
  }
  var id = 0;
  var _transitionManager, _queue, _rafId, _resizeObserver, _Shuffle_instances, validateStyles_fn, filter_fn, getFilteredSets_fn, doesPassFilter_fn, updateItemCount_fn, getItems_fn, mergeNewItems_fn, getFilteredItems_fn, getConcealedItems_fn, getColumnSize_fn, getGutterSize_fn, setColumns_fn, setContainerSize_fn, getContainerSize_fn, getStaggerAmount_fn, resetCols_fn, layout_fn, getNextPositions_fn, getItemPosition_fn, shrink_fn, handleResizeCallback_fn, whenTransitionDone_fn, getTransitionFunction_fn, processQueue_fn, startTransitions_fn, cancelMovement_fn, movementFinished_fn, _a3;
  var Shuffle = (_a3 = class extends TinyEmitter {
    /**
    * Categorize, sort, and filter a responsive grid of items.
    *
    * @param element An element which is the parent container for the grid items.
    * @param options Options object.
    * @constructor
    */
    constructor(element, options = {}) {
      super();
      __privateAdd(this, _Shuffle_instances);
      __publicField(this, "element");
      __publicField(this, "sizer");
      __publicField(this, "options");
      __publicField(this, "lastSort");
      __publicField(this, "group");
      __publicField(this, "lastFilter");
      __publicField(this, "isEnabled");
      __publicField(this, "isDestroyed");
      __publicField(this, "isInitialized");
      __publicField(this, "isTransitioning");
      __publicField(this, "id");
      __publicField(this, "items");
      __publicField(this, "sortedItems");
      __publicField(this, "visibleItems");
      __publicField(this, "cols");
      __publicField(this, "colWidth");
      __publicField(this, "containerWidth");
      __publicField(this, "positions");
      __privateAdd(this, _transitionManager);
      __privateAdd(this, _queue);
      __privateAdd(this, _rafId);
      __privateAdd(this, _resizeObserver, null);
      this.options = {
        ..._a3.options,
        ...options
      };
      this.lastSort = {};
      this.group = _a3.ALL_ITEMS;
      this.lastFilter = _a3.ALL_ITEMS;
      this.isEnabled = true;
      this.isDestroyed = false;
      this.isInitialized = false;
      __privateSet(this, _transitionManager, createTransitionManager());
      this.isTransitioning = false;
      __privateSet(this, _queue, []);
      const el = resolveElementOption(element);
      if (!el) throw new TypeError("Shuffle needs to be initialized with an element.");
      this.element = el;
      this.id = `shuffle_${id}`;
      id += 1;
      this.items = __privateMethod(this, _Shuffle_instances, getItems_fn).call(this);
      this.sortedItems = this.items;
      this.sizer = resolveElementOption(this.options.sizer, this.element);
      this.element.classList.add(_a3.Classes.BASE);
      initItems(this.items);
      if (document.readyState !== "complete") {
        const layout = this.layout.bind(this);
        window.addEventListener("load", function onLoad() {
          window.removeEventListener("load", onLoad);
          layout();
        });
      }
      const containerCss = globalThis.getComputedStyle(this.element, null);
      const containerWidth = _a3.getSize(this.element).width;
      __privateMethod(this, _Shuffle_instances, validateStyles_fn).call(this, containerCss);
      __privateMethod(this, _Shuffle_instances, setColumns_fn).call(this, containerWidth);
      this.filter(this.options.group, this.options.initialSort);
      __privateSet(this, _rafId, null);
      __privateSet(this, _resizeObserver, new ResizeObserver(__privateMethod(this, _Shuffle_instances, handleResizeCallback_fn).bind(this)));
      __privateGet(this, _resizeObserver).observe(this.element);
      this.element.offsetWidth;
      this.setItemTransitions(this.items);
      this.element.style.transition = `height ${this.options.speed}ms ${this.options.easing}`;
      this.isInitialized = true;
    }
    on(event, callback, context) {
      return super.on(event, callback, context);
    }
    once(event, callback, context) {
      return super.once(event, callback, context);
    }
    emit(event, data) {
      if (this.isDestroyed) return this;
      return super.emit(event, data);
    }
    off(event, callback) {
      return super.off(event, callback);
    }
    /**
    * Sets css transform transition on a group of elements. This is not executed
    * at the same time as `item.init` so that transitions don't occur upon
    * initialization of a new Shuffle instance.
    * @param items Shuffle items to set transitions on.
    * @protected
    */
    setItemTransitions(items) {
      const { speed, easing } = this.options;
      const positionProps = this.options.useTransforms ? ["transform"] : ["top", "left"];
      const cssProps = Object.keys(ShuffleItem.Css.HIDDEN.before);
      const properties = [...positionProps, ...cssProps].join(",");
      for (const item of items) {
        item.element.style.transitionDuration = `${speed}ms`;
        item.element.style.transitionTimingFunction = easing;
        item.element.style.transitionProperty = properties;
      }
    }
    /**
    * Mutate positions before they're applied.
    * @param itemRects Item data objects.
    * @param containerWidth Width of the containing element.
    * @protected
    */
    getTransformedPositions(itemRects, containerWidth) {
      return getCenteredPositions(itemRects, containerWidth);
    }
    /**
    * Returns styles which will be applied to the an item for a transition.
    * @param item Item to get styles for. Should have updated scale and point properties.
    * @param styleObject Extra styles that will be used in the transition.
    * @return Transforms for transitions, left/top for animate.
    */
    getStylesForTransition(item, styleObject) {
      const styles = { ...styleObject };
      if (this.options.useTransforms) styles.transform = `translate(${this.options.isRTL ? "-" : ""}${this.options.roundTransforms ? Math.round(item.point.x) : item.point.x}px, ${this.options.roundTransforms ? Math.round(item.point.y) : item.point.y}px) scale(${item.scale})`;
      else {
        if (this.options.isRTL) styles.right = `${item.point.x}px`;
        else styles.left = `${item.point.x}px`;
        styles.top = `${item.point.y}px`;
      }
      return styles;
    }
    /**
    * The magic. This is what makes the plugin 'shuffle'
    * @param category Category to filter by. Can be a function, string, or array of strings.
    * @param sortOptions A sort object which can sort the visible set
    */
    filter(category, sortOptions) {
      if (!this.isEnabled) return;
      if (!category || typeof category !== "function" && category.length === 0) category = _a3.ALL_ITEMS;
      __privateMethod(this, _Shuffle_instances, filter_fn).call(this, category);
      __privateMethod(this, _Shuffle_instances, shrink_fn).call(this);
      __privateMethod(this, _Shuffle_instances, updateItemCount_fn).call(this);
      this.sort(sortOptions);
    }
    /**
    * Gets the visible elements, sorts them, and passes them to layout.
    * @param sortOptions The options object to pass to `sorter`.
    */
    sort(sortOptions = this.lastSort) {
      if (!this.isEnabled) return;
      __privateMethod(this, _Shuffle_instances, resetCols_fn).call(this);
      const items = sorter(__privateMethod(this, _Shuffle_instances, getFilteredItems_fn).call(this), sortOptions);
      this.sortedItems = items;
      __privateMethod(this, _Shuffle_instances, layout_fn).call(this, items);
      __privateMethod(this, _Shuffle_instances, processQueue_fn).call(this);
      __privateMethod(this, _Shuffle_instances, setContainerSize_fn).call(this);
      this.lastSort = sortOptions;
    }
    /**
    * Reposition everything.
    * @param options options object
    * @param options.recalculateSizes Whether to calculate column, gutter, and container widths again.
    * @param options.force By default, `update` does nothing if the instance is disabled. Setting this
    *    to true forces the update to happen regardless.
    */
    update({ recalculateSizes = true, force = false } = {}) {
      if (this.isEnabled || force) {
        if (recalculateSizes) __privateMethod(this, _Shuffle_instances, setColumns_fn).call(this);
        this.sort();
      }
    }
    /**
    * Use this instead of `update()` if you don't need the columns and gutters updated
    * Maybe an image inside `shuffle` loaded (and now has a height), which means calculations
    * could be off.
    */
    layout() {
      this.update({ recalculateSizes: true });
    }
    /**
    * New items have been appended to shuffle. Mix them in with the current
    * filter or sort status.
    * @param newItems Collection of new items.
    */
    add(newItems) {
      const items = arrayUnique(newItems).map((el) => new ShuffleItem(el, this.options.isRTL));
      initItems(items);
      __privateMethod(this, _Shuffle_instances, resetCols_fn).call(this);
      const sortedItems = sorter(__privateMethod(this, _Shuffle_instances, mergeNewItems_fn).call(this, items), this.lastSort);
      const allSortedItemsSet = __privateMethod(this, _Shuffle_instances, filter_fn).call(this, this.lastFilter, sortedItems);
      const itemPositions = __privateMethod(this, _Shuffle_instances, getNextPositions_fn).call(this, allSortedItemsSet.visible);
      for (let i = 0; i < allSortedItemsSet.visible.length; i += 1) {
        const item = allSortedItemsSet.visible[i];
        if (items.includes(item)) {
          item.point = itemPositions[i];
          applyHiddenState(item);
          item.applyCss(this.getStylesForTransition(item, {}));
        }
      }
      for (const item of allSortedItemsSet.hidden) if (items.includes(item)) applyHiddenState(item);
      this.element.offsetWidth;
      this.setItemTransitions(items);
      this.items = __privateMethod(this, _Shuffle_instances, mergeNewItems_fn).call(this, items);
      this.filter(this.lastFilter);
    }
    /**
    * Disables shuffle from updating dimensions and layout on resize
    */
    disable() {
      this.isEnabled = false;
    }
    /**
    * Enables shuffle again
    * @param isUpdateLayout if undefined, shuffle will update columns and gutters
    */
    enable(isUpdateLayout = true) {
      this.isEnabled = true;
      if (isUpdateLayout) this.update();
    }
    /**
    * Remove 1 or more shuffle items.
    * @param elements An array containing one or more elements in shuffle
    */
    remove(elements) {
      if (elements.length === 0) return;
      const collection = arrayUnique(elements);
      const oldItems = collection.map((element) => this.getItemByElement(element)).filter(Boolean);
      const handleLayout = () => {
        disposeItems(oldItems);
        for (const element of collection) element.remove();
        this.emit(_a3.EventType.REMOVED, {
          type: _a3.EventType.REMOVED,
          shuffle: this,
          collection
        });
      };
      toggleFilterClasses({
        visible: [],
        hidden: oldItems
      });
      __privateMethod(this, _Shuffle_instances, shrink_fn).call(this, oldItems);
      this.sort();
      this.items = this.items.filter((item) => !oldItems.includes(item));
      __privateMethod(this, _Shuffle_instances, updateItemCount_fn).call(this);
      this.once(_a3.EventType.LAYOUT, handleLayout);
    }
    /**
    * Retrieve a shuffle item by its element.
    * @param element Element to look for.
    * @return A shuffle item or undefined if it's not found.
    */
    getItemByElement(element) {
      return this.items.find((item) => item.element === element);
    }
    /**
    * Dump the elements currently stored and reinitialize all child elements which
    * match the `itemSelector`.
    */
    resetItems() {
      disposeItems(this.items);
      this.isInitialized = false;
      this.items = __privateMethod(this, _Shuffle_instances, getItems_fn).call(this);
      initItems(this.items);
      this.once(_a3.EventType.LAYOUT, () => {
        this.setItemTransitions(this.items);
        this.isInitialized = true;
      });
      this.filter(this.lastFilter);
    }
    /**
    * Destroys shuffle, removes events, styles, and classes
    */
    destroy() {
      __privateMethod(this, _Shuffle_instances, cancelMovement_fn).call(this);
      if (__privateGet(this, _resizeObserver)) {
        __privateGet(this, _resizeObserver).unobserve(this.element);
        __privateSet(this, _resizeObserver, null);
      }
      this.element.classList.remove("shuffle");
      this.element.removeAttribute("style");
      disposeItems(this.items);
      this.items.length = 0;
      this.sortedItems.length = 0;
      this.sizer = null;
      this.element = null;
      this.isDestroyed = true;
      this.isEnabled = false;
    }
  }, _transitionManager = new WeakMap(), _queue = new WeakMap(), _rafId = new WeakMap(), _resizeObserver = new WeakMap(), _Shuffle_instances = new WeakSet(), /**
  * Ensures the shuffle container has the css styles it needs applied to it.
  * @param styles Key value pairs for position and overflow.
  */
  validateStyles_fn = function(styles) {
    if (styles.position === "static") this.element.style.position = "relative";
    if (styles.overflow !== "hidden") this.element.style.overflow = "hidden";
  }, /**
  * Filter the elements by a category.
  * @param category Category to filter by. If it's given, the last category will be used to filter the items.
  * @param collection Optionally filter a collection. Defaults to all the items.
  * @return Object with visible and hidden arrays.
  */
  filter_fn = function(category = this.lastFilter, collection = this.items) {
    const set = __privateMethod(this, _Shuffle_instances, getFilteredSets_fn).call(this, category, collection);
    toggleFilterClasses(set);
    this.lastFilter = category;
    if (typeof category === "string") this.group = category;
    return set;
  }, /**
  * Returns an object containing the visible and hidden elements.
  * @param category Category or function to filter by.
  * @param items A collection of items to filter.
  */
  getFilteredSets_fn = function(category, items) {
    let visible = [];
    const hidden = [];
    if (category === _a3.ALL_ITEMS) visible = items;
    else for (const item of items) if (__privateMethod(this, _Shuffle_instances, doesPassFilter_fn).call(this, category, item.element)) visible.push(item);
    else hidden.push(item);
    return {
      visible,
      hidden
    };
  }, /**
  * Test an item to see if it passes a category.
  * @param category Category or function to filter by.
  * @param element An element to test.
  * @return Whether it passes the category/filter.
  */
  doesPassFilter_fn = function(category, element) {
    const attr = element.dataset[_a3.FILTER_ATTRIBUTE_KEY] ?? "";
    return matchesFilter(this.options.delimiter ? attr.split(this.options.delimiter) : JSON.parse(attr), category, {
      filterMode: this.options.filterMode,
      element,
      instance: this
    });
  }, /**
  * Updates the visible item count.
  */
  updateItemCount_fn = function() {
    this.visibleItems = __privateMethod(this, _Shuffle_instances, getFilteredItems_fn).call(this).length;
  }, getItems_fn = function() {
    return Array.from(this.element.children).filter((el) => el.matches(this.options.itemSelector)).map((el) => new ShuffleItem(el, this.options.isRTL));
  }, /**
  * Combine the current items array with a new one and sort it by DOM order.
  * @param items Items to track.
  */
  mergeNewItems_fn = function(items) {
    const children = Array.from(this.element.children);
    return sorter([...this.items, ...items], { by(element) {
      return children.indexOf(element);
    } });
  }, getFilteredItems_fn = function() {
    return this.items.filter((item) => item.isVisible);
  }, getConcealedItems_fn = function() {
    return this.items.filter((item) => !item.isVisible);
  }, /**
  * Returns the column size, based on column width and sizer options.
  * @param containerWidth Size of the parent container.
  * @param gutterSize Size of the gutters.
  */
  getColumnSize_fn = function(containerWidth, gutterSize) {
    let size;
    if (typeof this.options.columnWidth === "function") size = this.options.columnWidth(containerWidth);
    else if (this.sizer) size = _a3.getSize(this.sizer).width;
    else if (this.options.columnWidth) size = this.options.columnWidth;
    else if (this.items.length > 0) size = _a3.getSize(this.items[0].element, true).width;
    else size = containerWidth;
    if (size === 0) size = containerWidth;
    return size + gutterSize;
  }, /**
  * Returns the gutter size, based on gutter width and sizer options.
  * @param containerWidth Size of the parent container.
  */
  getGutterSize_fn = function(containerWidth) {
    if (typeof this.options.gutterWidth === "function") return this.options.gutterWidth(containerWidth);
    if (this.sizer) return getNumberStyle(this.sizer, "marginLeft");
    if (this.options.gutterWidth) return this.options.gutterWidth;
    return 0;
  }, /**
  * Calculate the number of columns to be used. Gets css if using sizer element.
  * @param containerWidth Optionally specify a container width if it's already available.
  */
  setColumns_fn = function(containerWidth = _a3.getSize(this.element).width) {
    const gutter = __privateMethod(this, _Shuffle_instances, getGutterSize_fn).call(this, containerWidth);
    const columnWidth = __privateMethod(this, _Shuffle_instances, getColumnSize_fn).call(this, containerWidth, gutter);
    let calculatedColumns = (containerWidth + gutter) / columnWidth;
    const threshold = this.options.columnThreshold;
    if (Math.abs(Math.round(calculatedColumns) - calculatedColumns) < threshold) calculatedColumns = Math.round(calculatedColumns);
    this.cols = Math.max(Math.floor(calculatedColumns || 0), 1);
    this.containerWidth = containerWidth;
    this.colWidth = columnWidth;
  }, /**
  * Adjust the height of the grid
  */
  setContainerSize_fn = function() {
    this.element.style.height = `${__privateMethod(this, _Shuffle_instances, getContainerSize_fn).call(this)}px`;
  }, /**
  * Based on the column heights, it returns the biggest one.
  */
  getContainerSize_fn = function() {
    return Math.max(...this.positions);
  }, /**
  * Get the clamped stagger amount.
  * @param index Index of the item to be staggered.
  */
  getStaggerAmount_fn = function(index) {
    return Math.min(index * this.options.staggerAmount, this.options.staggerAmountMax);
  }, /**
  * Zeros out the y columns array, which is used to determine item placement.
  */
  resetCols_fn = function() {
    let i = this.cols;
    this.positions = [];
    while (i) {
      i -= 1;
      this.positions.push(0);
    }
  }, /**
  * Loops through each item that should be shown and calculates the x, y position.
  * @param items Array of items that will be shown/layed out in order in their array.
  */
  layout_fn = function(items) {
    const itemPositions = __privateMethod(this, _Shuffle_instances, getNextPositions_fn).call(this, items);
    let count = 0;
    for (let i = 0; i < items.length; i += 1) {
      const item = items[i];
      const callback = () => {
        item.applyCss(ShuffleItem.Css.VISIBLE.after);
      };
      if (Point.equals(item.point, itemPositions[i]) && !item.isHidden) {
        item.applyCss(ShuffleItem.Css.VISIBLE.before);
        callback();
        continue;
      }
      item.point = itemPositions[i];
      item.scale = ShuffleItem.Scale.VISIBLE;
      item.isHidden = false;
      const styles = this.getStylesForTransition(item, ShuffleItem.Css.VISIBLE.before);
      styles.transitionDelay = `${__privateMethod(this, _Shuffle_instances, getStaggerAmount_fn).call(this, count)}ms`;
      __privateGet(this, _queue).push({
        item,
        styles,
        callback
      });
      count += 1;
    }
  }, /**
  * Return an array of Point instances representing the future positions of
  * each item.
  * @param items Array of sorted shuffle items.
  */
  getNextPositions_fn = function(items) {
    if (this.options.isCentered) {
      const itemsData = items.map((item, i) => {
        const itemSize = _a3.getSize(item.element, true);
        const point = __privateMethod(this, _Shuffle_instances, getItemPosition_fn).call(this, itemSize);
        return new Rect(point.x, point.y, itemSize.width, itemSize.height, i);
      });
      return this.getTransformedPositions(itemsData, this.containerWidth);
    }
    return items.map((item) => __privateMethod(this, _Shuffle_instances, getItemPosition_fn).call(this, _a3.getSize(item.element, true)));
  }, /**
  * Determine the location of the next item, based on its size.
  * @param itemSize Object with width and height.
  */
  getItemPosition_fn = function(itemSize) {
    return getItemPosition({
      itemSize,
      positions: this.positions,
      gridSize: this.colWidth,
      total: this.cols,
      threshold: this.options.columnThreshold,
      buffer: this.options.buffer
    });
  }, /**
  * Hides the elements that don't match our filter.
  * @param collection Collection to shrink.
  */
  shrink_fn = function(collection = __privateMethod(this, _Shuffle_instances, getConcealedItems_fn).call(this)) {
    let count = 0;
    for (const item of collection) {
      const callback = () => {
        item.applyCss(ShuffleItem.Css.HIDDEN.after);
      };
      if (item.isHidden) {
        item.applyCss(ShuffleItem.Css.HIDDEN.before);
        callback();
        continue;
      }
      item.scale = ShuffleItem.Scale.HIDDEN;
      item.isHidden = true;
      const styles = this.getStylesForTransition(item, ShuffleItem.Css.HIDDEN.before);
      styles.transitionDelay = `${__privateMethod(this, _Shuffle_instances, getStaggerAmount_fn).call(this, count)}ms`;
      __privateGet(this, _queue).push({
        item,
        styles,
        callback
      });
      count += 1;
    }
  }, /**
  * Resize handler.
  * @param entries
  */
  handleResizeCallback_fn = function(entries) {
    if (!this.isEnabled || this.isDestroyed) return;
    for (const entry of entries) if (Math.round(entry.contentRect.width) !== Math.round(this.containerWidth)) {
      cancelAnimationFrame(__privateGet(this, _rafId));
      __privateSet(this, _rafId, requestAnimationFrame(() => {
        this.update();
      }));
    }
  }, /**
  * Listen for the transition end on an element and execute the itemCallback
  * when it finishes.
  * @param element Element to listen on.
  * @param itemCallback Callback for the item.
  * @param done Callback to notify `parallel` that this one is done.
  */
  whenTransitionDone_fn = function(element, itemCallback, done) {
    __privateGet(this, _transitionManager).waitForTransition(element, (evt) => {
      itemCallback();
      done(null, evt);
    });
  }, /**
  * Return a function which will set CSS styles and call the `done` function
  * when (if) the transition finishes.
  * @param opts Transition object.
  */
  getTransitionFunction_fn = function(opts) {
    return (done) => {
      opts.item.applyCss(opts.styles);
      __privateMethod(this, _Shuffle_instances, whenTransitionDone_fn).call(this, opts.item.element, opts.callback, done);
    };
  }, /**
  * Execute the styles gathered in the style queue. This applies styles to elements,
  * triggering transitions.
  */
  processQueue_fn = function() {
    if (this.isTransitioning) __privateMethod(this, _Shuffle_instances, cancelMovement_fn).call(this);
    const hasSpeed = typeof this.options.speed === "number" && this.options.speed > 0;
    const hasQueue = __privateGet(this, _queue).length > 0;
    if (hasQueue && hasSpeed && this.isInitialized) __privateMethod(this, _Shuffle_instances, startTransitions_fn).call(this, __privateGet(this, _queue));
    else if (hasQueue) {
      styleImmediately(__privateGet(this, _queue));
      this.emit(_a3.EventType.LAYOUT, {
        type: _a3.EventType.LAYOUT,
        shuffle: this
      });
    } else this.emit(_a3.EventType.LAYOUT, {
      type: _a3.EventType.LAYOUT,
      shuffle: this
    });
    __privateGet(this, _queue).length = 0;
  }, /**
  * Wait for each transition to finish, the emit the layout event.
  * Array of transition objects.
  */
  startTransitions_fn = function(transitions) {
    this.isTransitioning = true;
    parallel(transitions.map((obj) => __privateMethod(this, _Shuffle_instances, getTransitionFunction_fn).call(this, obj)), __privateMethod(this, _Shuffle_instances, movementFinished_fn).bind(this));
  }, cancelMovement_fn = function() {
    __privateGet(this, _transitionManager).cancelAll();
    this.isTransitioning = false;
  }, movementFinished_fn = function() {
    this.isTransitioning = false;
    this.emit(_a3.EventType.LAYOUT, {
      type: _a3.EventType.LAYOUT,
      shuffle: this
    });
  }, __publicField(_a3, "getSize", getSize), __publicField(_a3, "ShuffleItem", ShuffleItem), __publicField(_a3, "ALL_ITEMS", "all"), __publicField(_a3, "FILTER_ATTRIBUTE_KEY", FILTER_ATTRIBUTE_KEY), __publicField(_a3, "EventType", EventType), __publicField(_a3, "Classes", Classes), __publicField(_a3, "FilterMode", FilterMode), __publicField(_a3, "options", DEFAULT_OPTIONS), __publicField(_a3, "Point", Point), __publicField(_a3, "Rect", Rect), _a3);

  // src/shufflecards.js
  var INSTANCE_KEY = "__shufflecards";
  var ITEM_SELECTOR = ".element-item";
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
    if (x === null || x === void 0) return [];
    return Array.isArray(x) ? x : [x];
  }
  function sortValue(element, key) {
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
    if (a === null) return 1;
    if (b === null) return -1;
    if (typeof a === "number" && typeof b === "number") return a - b;
    return String(a) < String(b) ? -1 : 1;
  }
  function makeComparator(keys, decreasing, randomKeys) {
    keys = asArray(keys);
    const sign = decreasing ? -1 : 1;
    return function(itemA, itemB) {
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
          const res2 = compareValues(va, vb);
          if (res2 !== 0) return res2;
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
    asArray(evals).forEach(function(key) {
      if (typeof options[key] === "string") {
        options[key] = new Function("return (" + options[key] + ");")();
      }
    });
    return options;
  }
  var ShuffleCards = class _ShuffleCards {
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
      this.shuffle.on(Shuffle.EventType.REMOVED, function(data) {
        if (window.Shiny && typeof window.Shiny.unbindAll === "function" && data && data.collection) {
          data.collection.forEach(function(el) {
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
      const existing = _ShuffleCards.get(el);
      if (existing && !existing.destroyed) return existing;
      return new _ShuffleCards(el, parseOptions(el));
    }
    // ---- internal events ------------------------------------------------------
    _onLayout() {
      this.updateNoCard();
      this.changeCallbacks.forEach(function(cb) {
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
      const keys = /* @__PURE__ */ new Map();
      this.shuffle.items.forEach(function(item) {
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
        this.shuffle.filter(function() {
          return false;
        });
      } else {
        this.shuffle.filter(groups);
      }
    }
    filterCustom(filterBy, filterList) {
      filterList = filterList || {};
      this.shuffle.filter(function(element) {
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
      const known = new Set(this.shuffle.items.map(function(item) {
        return item.element;
      }));
      const elements = [];
      const missing = [];
      asArray(ids).forEach(function(id2) {
        const el = document.getElementById(id2);
        if (el === null) missing.push(id2);
        else if (!known.has(el)) elements.push(el);
      });
      if (elements.length > 0) {
        this.shuffle.add(elements);
        this.resort();
      }
      if (missing.length > 0 && attempt < 20) {
        setTimeout(function() {
          self.add(missing, attempt + 1);
        }, 50);
      }
    }
    remove(ids) {
      const self = this;
      const elements = asArray(ids).map(function(id2) {
        return document.getElementById(id2);
      }).filter(function(el) {
        return el !== null && el.parentNode === self.element;
      });
      if (elements.length > 0) this.shuffle.remove(elements);
    }
    updateCard(id2, args, title, groups) {
      const card = document.getElementById(id2);
      if (!card) return;
      if (args) {
        const numKeys = asArray(readJSONAttr(card, "data-sc-isnum", []));
        Object.keys(args).forEach(function(key) {
          const value = args[key];
          card.setAttribute("data-" + key, value);
          const pos = numKeys.indexOf(key);
          if (typeof value === "number" && pos < 0) numKeys.push(key);
          if (typeof value !== "number" && pos >= 0) numKeys.splice(pos, 1);
        });
        card.setAttribute("data-sc-isnum", JSON.stringify(numKeys));
      }
      if (title !== void 0 && title !== null) {
        let titleEl = card.querySelector(".sc-title");
        if (!titleEl) {
          titleEl = document.createElement("h4");
          titleEl.className = "sc-title";
          const closeBtn = card.querySelector(".sc-remove");
          card.insertBefore(titleEl, closeBtn ? closeBtn.nextSibling : card.firstChild);
        }
        titleEl.textContent = title;
      }
      if (groups !== void 0 && groups !== null) {
        card.setAttribute("data-groups", JSON.stringify(asArray(groups)));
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
        items: this.shuffle.items.map(function(item) {
          return {
            index: item.id,
            isVisible: item.isVisible,
            id: item.element.id || null
          };
        })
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
  };
  function handleSortButtonClick(event) {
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
  function initContainers(scope) {
    (scope || document).querySelectorAll(".shuffle-container[data-shufflecards]").forEach(function(el) {
      ShuffleCards.fromContainer(el);
    });
  }

  // src/shiny.js
  function registerShinyBinding(Shiny) {
    const $ = window.jQuery;
    const binding = new Shiny.InputBinding();
    $.extend(binding, {
      find: function(scope) {
        return $(scope).find(".shuffle-container[data-shufflecards]");
      },
      initialize: function(el) {
        ShuffleCards.fromContainer(el);
      },
      getId: function(el) {
        return el.id;
      },
      getValue: function(el) {
        return ShuffleCards.fromContainer(el).getState();
      },
      setValue: function(el, value) {
      },
      subscribe: function(el, callback) {
        ShuffleCards.fromContainer(el).onChange(function() {
          callback();
        });
      },
      unsubscribe: function(el) {
        const instance = ShuffleCards.get(el);
        if (!instance) return;
        instance.offChange();
        setTimeout(function() {
          if (!el.isConnected) instance.destroy();
        }, 0);
      },
      receiveMessage: function(el, data) {
        ShuffleCards.fromContainer(el).handleMessage(data);
      }
    });
    Shiny.inputBindings.register(binding, "shufflecards.shuffle");
  }

  // src/index.js
  if (!window.ShuffleCards) {
    window.Shuffle = Shuffle;
    window.ShuffleCards = ShuffleCards;
    document.addEventListener("click", handleSortButtonClick);
    if (document.readyState === "loading") {
      document.addEventListener("DOMContentLoaded", function() {
        initContainers(document);
      });
    } else {
      initContainers(document);
    }
    if (typeof window.Shiny !== "undefined" && window.Shiny.InputBinding) {
      registerShinyBinding(window.Shiny);
    }
  }
})();
