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

function buildHiddenInput(name, value) {
  var input = document.createElement("input");
  input.type = "hidden";
  input.name = name;
  input.value = value;
  return input;
}

function populateDuplicateActions(container, link) {
  if (container.getAttribute("data-populated") === "true") return;

  var csrfMeta = document.querySelector('meta[name="csrf-token"]');
  var csrfToken = csrfMeta ? csrfMeta.getAttribute("content") : "";

  var commentUrl = link.getAttribute("data-comment-url");
  if (commentUrl) {
    var commentForm = document.createElement("form");
    commentForm.method = "post";
    commentForm.action = commentUrl;
    commentForm.acceptCharset = "UTF-8";
    if (csrfToken) commentForm.appendChild(buildHiddenInput("authenticity_token", csrfToken));

    var textarea = document.createElement("textarea");
    textarea.name = "comment[text]";
    textarea.rows = 2;
    textarea.className = "text";
    textarea.style.width = "98%";
    commentForm.appendChild(textarea);
    commentForm.appendChild(document.createElement("br"));

    var submitWrap = document.createElement("div");
    submitWrap.className = "comments-actions";
    var submit = document.createElement("input");
    submit.type = "submit";
    submit.name = "commit";
    submit.value = "Comment";
    submit.className = "action comment-button";
    submitWrap.appendChild(submit);
    commentForm.appendChild(submitWrap);
    container.appendChild(commentForm);
  }

  var deleteUrl = link.getAttribute("data-delete-url");
  if (deleteUrl) {
    var deleteWrap = document.createElement("div");
    deleteWrap.className = "comments-actions";
    deleteWrap.style.justifyContent = "flex-end";
    var deleteForm = document.createElement("form");
    deleteForm.method = "post";
    deleteForm.action = deleteUrl;
    deleteForm.className = "inline-form";
    deleteForm.appendChild(buildHiddenInput("_method", "delete"));
    if (csrfToken) deleteForm.appendChild(buildHiddenInput("authenticity_token", csrfToken));

    var deleteBtn = document.createElement("button");
    deleteBtn.type = "submit";
    deleteBtn.className = "action delete";
    deleteBtn.textContent = "Delete Entry";
    deleteForm.appendChild(deleteBtn);
    deleteWrap.appendChild(deleteForm);
    container.appendChild(deleteWrap);
  }

  container.setAttribute("data-populated", "true");
}

document.addEventListener("click", function(event) {
  var dupActionsLink = event.target.closest ? event.target.closest("[data-toggle-duplicate-actions]") : null;
  if (dupActionsLink) {
    event.preventDefault();
    var dupId = dupActionsLink.getAttribute("data-toggle-duplicate-actions");
    var container = document.getElementById("comments-" + dupId);
    if (!container) return;
    populateDuplicateActions(container, dupActionsLink);
    toggle("comments-" + dupId);
    return;
  }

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
