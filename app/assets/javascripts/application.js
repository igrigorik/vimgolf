function toggle(id) {
  var el = document.getElementById(id);
  if (!el) return;

  if (el.style.display === "block") {
    el.style.display = "none";
  } else {
    el.style.display = "block";
  }
}

document.addEventListener("DOMContentLoaded", function() {
  if (typeof prettyPrint === "function") {
    prettyPrint();
  }
});
