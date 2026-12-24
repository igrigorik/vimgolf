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
