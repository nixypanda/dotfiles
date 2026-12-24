/*
 * Glance ships light and dark theme presets but does not follow the OS or
 * browser color-scheme preference. This script keeps the page in sync with
 * prefers-color-scheme, including live changes while the page is open, by
 * asking Glance for the matching theme and swapping in its CSS.
 */
(function () {
  "use strict";

  var media = window.matchMedia("(prefers-color-scheme: dark)");
  var pending = null;

  function desiredTheme() {
    return media.matches ? "default" : "default-light";
  }

  function fallbackScheme(key) {
    return key === "default" ? "dark" : "light";
  }

  function setColorScheme(scheme) {
    var meta = document.querySelector('meta[name="color-scheme"]');
    if (meta) {
      meta.setAttribute("content", scheme);
    }
  }

  function applyTheme(key, scheme, css) {
    var style = document.getElementById("theme-style");
    if (style && typeof css === "string") {
      style.textContent = css;
    }

    var root = document.documentElement;
    root.setAttribute("data-theme", key);
    root.setAttribute("data-scheme", scheme);

    if (typeof pageData !== "undefined" && pageData) {
      pageData.theme = key;
    }

    setColorScheme(scheme);
  }

  function sync() {
    var key = desiredTheme();
    var root = document.documentElement;

    if (root.getAttribute("data-theme") === key) {
      setColorScheme(root.getAttribute("data-scheme") || fallbackScheme(key));
      return;
    }

    // A request for the same key is already in flight.
    if (pending === key) {
      return;
    }
    pending = key;

    var base = (typeof pageData !== "undefined" && pageData.baseURL) || "";
    var before = root.getAttribute("data-theme");

    fetch(base + "/api/set-theme/" + key, { method: "POST" })
      .then(function (response) {
        if (!response.ok) {
          throw new Error("set-theme failed with status " + response.status);
        }
        var scheme = response.headers.get("X-Scheme") || fallbackScheme(key);
        return response.text().then(function (css) {
          // A manual theme-picker choice may have landed while in flight.
          if (document.documentElement.getAttribute("data-theme") === before) {
            applyTheme(key, scheme, css);
          }
        });
      })
      .catch(function (error) {
        console.warn("theme-sync: could not switch theme", error);
      })
      .then(function () {
        pending = null;
        if (desiredTheme() !== key) {
          sync();
        }
      });
  }

  media.addEventListener("change", sync);
  sync();
})();
