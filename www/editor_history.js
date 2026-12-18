(function () {
  "use strict";
  var state = {key:"", undo:false, redo:false};

  function applyState(update) {
    state = update || {key:"", undo:false, redo:false};
    ["undo", "redo"].forEach(function (direction) {
      var button = document.getElementById("history_" + direction);
      if (button) button.disabled = !state[direction];
    });
  }

  function send(direction) {
    if (!state.key || !window.Shiny || !window.Shiny.setInputValue) return false;
    var key = state.key;
    function commit() {
      if (key !== state.key) return;
      window.Shiny.setInputValue("editor_history_action",
        {key:key, direction:direction}, {priority:"event"});
    }
    // A final Graph change might still be travelling through the browser
    // patch queue, especially a just-blurred text field. Await its ACK.
    if (key.indexOf("graph/") === 0 &&
        typeof window.ggplotGuiBrowserPatchDeferForTextBoundary === "function" &&
        window.ggplotGuiBrowserPatchDeferForTextBoundary(commit)) return true;
    if (!state[direction]) return false;
    commit();
    return true;
  }

  document.addEventListener("click", function (event) {
    if (!event.target || !event.target.closest) return;
    var button = event.target.closest("#history_undo,#history_redo");
    if (button && !button.disabled) send(button.id === "history_undo" ? "undo" : "redo");
  });

  document.addEventListener("keydown", function (event) {
    if (!(event.ctrlKey || event.metaKey) || event.altKey || event.defaultPrevented ||
        event.isComposing || event.repeat || event.keyCode === 229) return;
    var target = event.target;
    if (target && target.closest && (target.isContentEditable ||
        target.closest("input:not([type]),input[type=text],input[type=number],input[type=search]," +
          "input[type=password],input[type=email],input[type=url],input[type=tel],textarea,select," +
          ".ace_editor,[role=textbox],[role=combobox],.modal,.selectize-control"))) return;
    if (document.querySelector(".modal.in,.project-load-overlay.visible,[inert] #history_undo")) return;
    var key = String(event.key || "").toLowerCase();
    var direction = key === "z" ? (event.shiftKey ? "redo" : "undo") :
      (key === "y" && !event.metaKey && !event.shiftKey ? "redo" : "");
    if (direction && send(direction)) event.preventDefault();
  });

  if (window.Shiny && window.Shiny.addCustomMessageHandler) {
    window.Shiny.addCustomMessageHandler("editor-history-state", applyState);
  }
  if (window.jQuery) window.jQuery(document).on("shiny:disconnected", function () { applyState(null); });
}());
