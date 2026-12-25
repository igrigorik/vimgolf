function toggle(id) {
  var el = document.getElementById(id);
  if (!el) return;

  if (el.style.display === "block") {
    el.style.display = "none";
  } else {
    el.style.display = "block";
  }
}

function copyTextToClipboard(text) {
  if (navigator.clipboard && window.isSecureContext) {
    return navigator.clipboard.writeText(text);
  }
  return new Promise(function(resolve, reject) {
    var textarea = document.createElement("textarea");
    textarea.value = text;
    textarea.setAttribute("readonly", "");
    textarea.style.position = "fixed";
    textarea.style.opacity = "0";
    document.body.appendChild(textarea);
    textarea.select();
    try {
      document.execCommand("copy") ? resolve() : reject(new Error("copy failed"));
    } catch (err) {
      reject(err);
    } finally {
      document.body.removeChild(textarea);
    }
  });
}

document.addEventListener("DOMContentLoaded", function() {
  if (typeof prettyPrint === "function") {
    prettyPrint();
  }
});

document.addEventListener("click", function(event) {
  var btn = event.target.closest ? event.target.closest("[data-copy-text]") : null;
  if (!btn) return;

  var text = btn.getAttribute("data-copy-text");
  if (!text) return;

  var original = btn.getAttribute("data-original-label") || btn.textContent;
  btn.setAttribute("data-original-label", original);

  copyTextToClipboard(text).then(function() {
    btn.textContent = "Copied!";
    setTimeout(function() {
      btn.textContent = original;
    }, 1500);
  }).catch(function() {
    btn.textContent = "Copy failed";
    setTimeout(function() {
      btn.textContent = original;
    }, 1500);
  });
});

function setDuplicateDrawerState(drawer, open) {
  if (!drawer) return;
  drawer.style.display = open ? "block" : "none";
  var toggleLink = document.querySelector('[data-toggle-drawer="' + drawer.id + '"]');
  if (toggleLink) {
    toggleLink.textContent = open ? "hide all" : "show all";
    toggleLink.setAttribute("aria-expanded", open ? "true" : "false");
  }
}

function revealDuplicateAnchor(hash) {
  if (!hash || hash.length < 2) return;
  var id = hash.charAt(0) === "#" ? hash.slice(1) : hash;
  if (!/^\d+$/.test(id)) return;

  var target = document.getElementById(id) || document.querySelector('[data-entry-id="' + id + '"]');
  if (!target) return;

  var drawer = target.closest ? target.closest(".duplicates-drawer") : null;
  if (drawer && drawer.style.display !== "block") {
    setDuplicateDrawerState(drawer, true);
  }

  var row = (target.closest && target.closest(".duplicate-row, .duplicate-own-preview, .success, .note")) || target;
  row.classList.remove("duplicate-highlight");
  void row.offsetWidth;
  row.classList.add("duplicate-highlight");
  if (row.scrollIntoView) {
    row.scrollIntoView({ block: "center" });
  }
}

document.addEventListener("click", function(event) {
  var toggleLink = event.target.closest ? event.target.closest("[data-toggle-drawer]") : null;
  if (toggleLink) {
    event.preventDefault();
    var drawerId = toggleLink.getAttribute("data-toggle-drawer");
    var drawer = document.getElementById(drawerId);
    if (!drawer) return;
    setDuplicateDrawerState(drawer, drawer.style.display !== "block");
    return;
  }

  var anchor = event.target.closest ? event.target.closest('a[href^="#"]') : null;
  if (anchor) {
    var href = anchor.getAttribute("href");
    if (href && /^#\d+$/.test(href)) {
      setTimeout(function() { revealDuplicateAnchor(href); }, 0);
    }
  }
});

document.addEventListener("DOMContentLoaded", function() {
  if (window.location.hash) {
    revealDuplicateAnchor(window.location.hash);
  }
});

window.addEventListener("hashchange", function() {
  revealDuplicateAnchor(window.location.hash);
});
