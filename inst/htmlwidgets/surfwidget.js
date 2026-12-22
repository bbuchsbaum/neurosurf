(function () {
  "use strict";

  function showFallback(el, message) {
    var mount = el.querySelector(".surfwidget-mount");
    var fallback = el.querySelector(".surfwidget-author-fallback");
    if (mount) mount.hidden = true;
    if (fallback) {
      if (message) fallback.textContent = message;
      fallback.hidden = false;
    }
  }

  function installFullscreen(el) {
    var toolbar = el.querySelector(".surfview-report-controls");
    if (!toolbar || toolbar.querySelector(".surfwidget-fullscreen")) return;

    var button = document.createElement("button");
    button.type = "button";
    button.className = "surfwidget-fullscreen";
    button.textContent = "\u2922";
    button.title = "Fullscreen";
    button.setAttribute("aria-label", "Show surface viewer fullscreen");
    if (!el.requestFullscreen) {
      button.disabled = true;
      button.title = "Fullscreen is unavailable in this browser";
    } else {
      button.addEventListener("click", function () {
        el.requestFullscreen().catch(function () {
          button.title = "Fullscreen could not be opened; the surface remains available here";
        });
      });
      el.addEventListener("fullscreenchange", function () { fitViewer(el); });
    }
    toolbar.appendChild(button);
  }

  function formatTick(v) {
    var s = Math.abs(v) >= 100 || v === Math.round(v) ? String(Math.round(v * 100) / 100)
      : String(Number(v.toPrecision(3)));
    return s.replace(/^-/, "−");
  }

  // A graphical colour key for the displayed map. The runtime's own legend is
  // a text range; keep it for screen readers and draw the scale beside it.
  // Only explicit colour arrays can be drawn; named runtime colormaps keep
  // the text legend.
  function renderColorbar(el, scene) {
    var toolbar = el.querySelector(".surfview-report-controls");
    if (!toolbar || !scene || !scene.layers) return;
    var bar = toolbar.querySelector(".surfwidget-colorbar");
    var text = Array.prototype.find.call(
      toolbar.querySelectorAll(":scope > span[aria-live]"),
      function (s) { return !s.style.color; }
    );
    var id = displayedLayerId(el, scene);
    var layer = scene.layers[id];
    var colors = layer && layer.colorMap;
    if (typeof colors === "string") colors = [colors];
    var lim = layer && layer.limits;
    if (!layer || !Array.isArray(colors) || colors.length < 2 || !lim ||
        !(lim[1] > lim[0]) || explicitColorsShown(el, id)) {
      if (bar) bar.hidden = true;
      if (text) {
        text.classList.remove("surfwidget-visually-hidden");
        // Explicit vertex colours have no scale, so no range is announced.
        text.style.display = explicitColorsShown(el, id) ? "none" : "";
      }
      return;
    }
    if (text) text.style.display = "";
    if (!bar) {
      bar = document.createElement("span");
      bar.className = "surfwidget-colorbar";
      bar.setAttribute("aria-hidden", "true");
      toolbar.insertBefore(bar, text ? text.nextSibling : null);
    }
    // Start the key's row explicitly so it and the fullscreen button share
    // the second toolbar row instead of wrapping one at a time.
    if (!toolbar.querySelector(".surfwidget-break")) {
      var brk = document.createElement("span");
      brk.className = "surfwidget-break";
      brk.setAttribute("aria-hidden", "true");
      toolbar.appendChild(brk);
    }
    if (text) text.classList.add("surfwidget-visually-hidden");
    bar.hidden = (layer.legend && layer.legend.visible === false);
    var pos = function (v) { return 100 * (v - lim[0]) / (lim[1] - lim[0]); };
    var stops = colors.map(function (c, i) {
      return c + " " + (100 * i / (colors.length - 1)).toFixed(2) + "%";
    }).join(", ");
    var thr = layer.threshold;
    // The hidden band, clipped to the scale: a one-sided threshold reaches
    // past one end of it.
    var band = Array.isArray(thr) && thr.length === 2 && thr[1] > thr[0]
      ? [Math.max(thr[0], lim[0]), Math.min(thr[1], lim[1])] : null;
    var gap = band && band[1] > band[0] ? [pos(band[0]), pos(band[1])] : null;
    var ticks = [lim[0]];
    if (gap && band[0] > lim[0]) ticks.push(band[0]);
    if (gap && band[1] < lim[1]) ticks.push(band[1]);
    ticks.push(lim[1]);
    if (!gap && lim[0] < 0 && lim[1] > 0) ticks.splice(1, 0, 0);
    var title = (layer.legend && layer.legend.title) || layer.label || id;
    bar.replaceChildren();
    var label = document.createElement("span");
    label.className = "surfwidget-colorbar-title";
    label.textContent = title + (layer.units ? " (" + layer.units + ")" : "");
    var scale = document.createElement("span");
    scale.className = "surfwidget-colorbar-scale";
    var ramp = document.createElement("span");
    ramp.className = "surfwidget-colorbar-ramp";
    ramp.style.background = "linear-gradient(to right, " + stops + ")";
    scale.appendChild(ramp);
    if (gap) {
      var hole = document.createElement("span");
      hole.className = "surfwidget-colorbar-gap";
      hole.style.left = gap[0] + "%";
      hole.style.width = (gap[1] - gap[0]) + "%";
      scale.appendChild(hole);
    }
    ticks.forEach(function (v, i) {
      var t = document.createElement("span");
      t.className = "surfwidget-colorbar-tick";
      t.style.left = pos(v) + "%";
      t.textContent = formatTick(v);
      if (i === 0) t.classList.add("is-first");
      if (i === ticks.length - 1) t.classList.add("is-last");
      scale.appendChild(t);
    });
    bar.append(label, scale);
  }

  function installColorbar(el, scene) {
    var toolbar = el.querySelector(".surfview-report-controls");
    var select = toolbar && toolbar.querySelector("select");
    renderColorbar(el, scene);
    if (select && !select.__surfwidgetColorbar) {
      select.__surfwidgetColorbar = true;
      select.addEventListener("change", function () {
        setTimeout(function () {
          syncExplicitColors(el, scene);
          renderColorbar(el, scene);
        }, 0);
      });
    }
  }

  // The surfview runtime sizes its canvas to the height we pass and stacks
  // the report toolbar above it, so size the canvas to what remains of the
  // container after the toolbar or the widget overflows into the page.
  function fitViewer(el) {
    var handle = el.__surfviewHandle;
    var mount = el.querySelector(".surfwidget-mount");
    if (!handle || !mount) return;
    var toolbar = mount.querySelector(".surfview-report-controls");
    var extra = toolbar ? toolbar.getBoundingClientRect().height : 0;
    var w = mount.clientWidth;
    var h = mount.clientHeight - extra;
    if (w > 0 && h > 0) handle.resize(w, h);
  }

  // The map the reader sees: the toolbar's choice, or the authored one.
  function displayedLayerId(el, scene) {
    var select = el.querySelector(".surfview-report-controls select");
    return select && select.value ? select.value : scene.selectedLayer;
  }

  function eachSurface(handle, fn) {
    handle.viewer.surfaces.forEach(function (surface, id) { fn(surface, id); });
  }

  var VERTEX_COLOR_LAYER = "surfwidget-vertex-colors";

  function explicitColorsShown(el, id) {
    return !!el.__surfwidgetColors && el.__surfwidgetColors.layerId === id;
  }

  // Explicit colours stand in for one map: they show, and that map is
  // transparent, only while it is the displayed one.
  function syncExplicitColors(el, scene) {
    var handle = el.__surfviewHandle;
    var state = el.__surfwidgetColors;
    if (!handle || !handle.viewer || !state) return;
    var shown = explicitColorsShown(el, displayedLayerId(el, scene));
    eachSurface(handle, function (surface) {
      if (surface.getLayer(VERTEX_COLOR_LAYER)) {
        surface.updateLayer(VERTEX_COLOR_LAYER,
          { visible: shown, opacity: scene.layers[state.layerId].opacity });
      }
      if (surface.getLayer(state.layerId)) {
        surface.updateLayer(state.layerId, { opacity: 0 });
      }
    });
  }

  function clearExplicitColors(el, scene) {
    var handle = el.__surfviewHandle;
    var state = el.__surfwidgetColors;
    if (!state) return;
    el.__surfwidgetColors = null;
    eachSurface(handle, function (surface) {
      if (surface.getLayer(VERTEX_COLOR_LAYER)) {
        surface.removeLayer(VERTEX_COLOR_LAYER);
      }
      if (surface.getLayer(state.layerId)) {
        surface.updateLayer(state.layerId,
          { opacity: scene.layers[state.layerId].opacity });
      }
    });
  }

  // "#RRGGBB[AA]" to four numbers in [0, 1]; null is transparent.
  function parseColor(color, out, offset) {
    if (color === null || color === undefined) return;
    var match = /^#([0-9a-f]{6})([0-9a-f]{2})?$/i.exec(color);
    if (!match) throw new Error("invalid vertex colour: " + color);
    var rgb = parseInt(match[1], 16);
    out[offset] = (rgb >> 16) / 255;
    out[offset + 1] = ((rgb >> 8) & 255) / 255;
    out[offset + 2] = (rgb & 255) / 255;
    out[offset + 3] = match[2] ? parseInt(match[2], 16) / 255 : 1;
  }

  // `colors` maps a hemisphere id to one colour per vertex. A flat array
  // runs through the hemispheres in scene order (left, then right). A single
  // colour covers every vertex.
  function setVertexColors(el, scene, colors) {
    var handle = el.__surfviewHandle;
    if (colors === null || colors === undefined) {
      clearExplicitColors(el, scene);
      return;
    }
    var buffers = {};
    var start = 0;
    var flat = Array.isArray(colors) && colors.length !== 1;
    var single = Array.isArray(colors) && colors.length === 1 ? colors : null;
    Object.keys(scene.geometries).forEach(function (id) {
      var n = scene.geometries[id].vertexCount;
      var side = single || (flat ? colors.slice(start, start + n) : colors[id]);
      start += n;
      if (!side) return;
      var one = side.length === 1;
      if (!one && side.length !== n) {
        throw new Error("hemisphere '" + id + "' has " + n +
          " vertices but received " + side.length + " colours");
      }
      var rgba = new Float32Array(4 * n);
      for (var i = 0; i < n; i++) parseColor(side[one ? 0 : i], rgba, 4 * i);
      buffers[id] = rgba;
    });
    if (flat && start !== colors.length) {
      throw new Error("the scene has " + start + " vertices but received " +
        colors.length + " colours");
    }
    clearExplicitColors(el, scene);
    el.__surfwidgetColors = { layerId: displayedLayerId(el, scene) };
    eachSurface(handle, function (surface, id) {
      if (!buffers[id]) return;
      surface.addLayer(new surfview.RGBALayer(VERTEX_COLOR_LAYER, buffers[id],
        { order: 1000, visible: true }));
    });
    syncExplicitColors(el, scene);
  }

  // The default colours for a range, by the rule R uses: one-sided ranges get
  // a one-sided palette, and a range spanning zero keeps the middle of the
  // two-sided palette at zero, each half spanning its own side.
  function centredPalette(palettes, lo, hi) {
    if (hi <= 0) return palettes.negative;
    if (lo >= 0) return palettes.positive;
    var colors = palettes.two_sided;
    var last = colors.length - 1;
    return colors.map(function (c, i) {
      var v = lo + (hi - lo) * i / last;
      var t = v < 0 ? 0.5 * (v - lo) / -lo : 0.5 + 0.5 * v / hi;
      return colors[Math.round(t * last)];
    });
  }

  // Calls act on the displayed map of every hemisphere. `scene` is this
  // widget's own record of the maps, so the colour key follows each change.
  // The colour-mapping calls return the map to view: the last of
  // "colour by data" and "colour explicitly" wins.
  function applyCall(el, scene, call) {
    var handle = el.__surfviewHandle;
    if (!handle || !handle.viewer || !call || !call.method) return;
    var args = call.args || [];
    var viewer = handle.viewer;
    var id = displayedLayerId(el, scene);
    var layer = scene.layers[id];
    var updateMap = function (updates) {
      clearExplicitColors(el, scene);
      eachSurface(handle, function (surface) {
        if (surface.getLayer(id)) surface.updateLayer(id, updates);
      });
    };
    switch (call.method) {
      case "setColorMap":
        if (id === "data") scene.autoPalette = null;
        updateMap({ colorMap: args[0] });
        layer.colorMap = args[0];
        break;
      case "setIRange":
        var updates = { range: [args[0], args[1]] };
        if (scene.autoPalette && id === "data") {
          updates.colorMap = centredPalette(scene.autoPalette, args[0], args[1]);
          layer.colorMap = updates.colorMap;
        }
        updateMap(updates);
        layer.limits = [args[0], args[1]];
        break;
      case "setThreshold":
        updateMap({ threshold: [args[0], args[1]] });
        layer.threshold = [args[0], args[1]];
        break;
      case "setVertexColors":
        setVertexColors(el, scene, args[0]);
        break;
      case "setAlpha":
        layer.opacity = args[0];
        if (explicitColorsShown(el, id)) {
          syncExplicitColors(el, scene);
        } else {
          eachSurface(handle, function (surface) {
            if (surface.getLayer(id)) surface.updateLayer(id, { opacity: args[0] });
          });
        }
        break;
      case "setZoom":
        viewer.setZoom(args[0]);
        break;
      case "setRotationSpeed":
        viewer.updateConfig({ rotationSpeed: args[0] });
        break;
      default:
        console.warn("surfwidget call is unsupported:", call.method);
        return;
    }
    renderColorbar(el, scene);
  }

  // One failing call must not lose the ones after it.
  function applyCalls(el, scene, calls) {
    (calls || []).forEach(function (call) {
      try {
        applyCall(el, scene, call);
      } catch (error) {
        console.error("surfwidget " + call.method + ": " + error.message);
      }
    });
  }

  // Calls change limits, thresholds and colours, never the value arrays, so
  // copying the layer records is enough to keep the payload untouched.
  function ownScene(scene) {
    var layers = {};
    Object.keys(scene.layers).forEach(function (id) {
      layers[id] = Object.assign({ opacity: 1 }, scene.layers[id]);
    });
    return Object.assign({}, scene, { layers: layers });
  }

  HTMLWidgets.widget({
    name: "surfwidget",
    type: "output",

    factory: function (el, width, height) {
      return {
        renderValue: function (x) {
          if (el.__surfviewHandle) el.__surfviewHandle.dispose();
          el.__surfwidgetColors = null;
          var scene = ownScene(x.scene);
          scene.autoPalette = x.autoPalette || null;
          el.__surfwidgetScene = scene;
          el.replaceChildren();
          el.classList.add("surfwidget-root");
          el.setAttribute("role", "group");
          el.setAttribute("aria-label", x.altText || "Interactive cortical surface");

          var mount = document.createElement("div");
          mount.className = "surfwidget-mount";
          var fallback = document.createElement("div");
          fallback.className = "surfwidget-author-fallback";
          fallback.textContent = x.fallback || "Interactive surface view unavailable.";
          fallback.hidden = true;
          el.append(mount, fallback);

          var options = Object.assign({}, x.options || {}, {
            width: width,
            height: height,
            baseUrl: document.baseURI,
            onError: function (error) {
              showFallback(el, (x.fallback || "Interactive surface view unavailable.") +
                " " + error.message);
            }
          });

          try {
            var handle = surfview.mountSurfView(mount, x.scene, options);
            el.__surfviewHandle = handle;
            handle.ready.then(function () {
              if (handle.viewer && x.config && Object.keys(x.config).length) {
                handle.viewer.updateConfig(x.config);
              }
              installFullscreen(el);
              installColorbar(el, scene);
              fitViewer(el);
              // Name the opening view so the toolbar shows where the reader is.
              if (x.initialView && typeof handle.setView === "function") {
                try { handle.setView(x.initialView); } catch (e) { /* keep framing */ }
              }
              applyCalls(el, scene, x.calls);
            }).catch(options.onError);
          } catch (error) {
            options.onError(error);
          }
        },

        resize: function () {
          fitViewer(el);
        }
      };
    }
  });

  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler("neurosurf-surfwidget-config", function (message) {
      var el = document.getElementById(message.id);
      var handle = el && el.__surfviewHandle;
      if (!handle) return;
      // A message may arrive before a lazily mounted viewer exists.
      handle.ready.then(function () {
        if (el.__surfviewHandle !== handle || !handle.viewer) return;
        var config = message.config;
        if (config && Object.keys(config).length) handle.viewer.updateConfig(config);
        applyCalls(el, el.__surfwidgetScene, message.calls);
      }).catch(function () { /* the mount already reported its failure */ });
    });
  }
}());
