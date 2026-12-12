/* shufflecards htmlwidget binding, built from srcjs/src/widget.js */
(() => {
  // src/widget.js
  HTMLWidgets.widget({
    name: "shuffle_widget",
    type: "output",
    factory: function(el, width, height) {
      let instance = null;
      let ctFilter = null;
      return {
        renderValue: function(x) {
          if (instance) {
            instance.destroy();
            instance = null;
          }
          if (ctFilter) {
            ctFilter.close();
            ctFilter = null;
          }
          el.classList.add("shufflecards-widget");
          if (x.use_bs_grid) {
            el.classList.add("row");
          } else {
            el.style.margin = "auto";
          }
          el.innerHTML = x.html;
          if (x.use_bs_grid) {
            const sizer = document.createElement("div");
            sizer.id = el.id + "-sizer";
            sizer.className = "sc-sizer col-sm-1";
            el.appendChild(sizer);
          }
          let nocard = document.getElementById(el.id + "-nodata");
          if (!nocard) {
            nocard = document.createElement("div");
            nocard.id = el.id + "-nodata";
            nocard.className = "shuffle-nodata";
            el.parentNode.insertBefore(nocard, el.nextSibling);
          }
          nocard.innerHTML = x.nocard || "";
          nocard.style.display = "none";
          instance = new window.ShuffleCards(el, x.options || {});
          if (x.settings && x.settings.crosstalk_group) {
            ctFilter = new crosstalk.FilterHandle();
            ctFilter.setGroup(x.settings.crosstalk_group);
            ctFilter.on("change", function(e) {
              if (e.value === null || e.value === void 0) {
                instance.showAll();
              } else {
                const keys = {};
                e.value.forEach(function(k) {
                  keys[k] = true;
                });
                instance.filterCustom("data-key", keys);
              }
            });
          }
        },
        resize: function(width2, height2) {
          if (instance) instance.update();
        },
        getInstance: function() {
          return instance;
        }
      };
    }
  });
})();
