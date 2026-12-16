// A client display boundary only: no ACK, timer, or server gate ownership.
window.ggplotGuiCreateProjectDisplayLifecycle = function(close, fail) {
  var plotId = 'graph_editor_single-plot';
  var pending = null;
  var trace = [];
  function brief(value) { return String(value == null ? '' : value).slice(0, 140); }
  function record(stage, extras) {
    var rec = Object.assign({stage:stage, generation:Number(window.ggplotGuiEditorActivationGeneration || 0), pendingGeneration:pending ? pending.generation : null}, extras || {});
    trace.push(rec);
    if (trace.length > 60) trace.shift();
    console.info('PROJECT-DISPLAY-DIAG', rec);
  }
  // Diagnostic-only probes of Shiny's public message/connection events.
  // Observe only: never ACK, retry, alter a message, or release an overlay.
  window.ggplotGuiProjectDisplayRecord = record;
  window.ggplotGuiProjectDisplayDebug = function() {
    var output = document.getElementById(plotId);
    var img = output && output.querySelector('img');
    var overlay = document.getElementById('project_load_overlay');
    var socket = window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.$socket;
    return {
      generation:Number(window.ggplotGuiEditorActivationGeneration || 0),
      editingGraph:String(window.ggplotGuiClientEditingGraph || ''),
      clientReady:!!window.ggplotGuiClientEditorReady,
      overlayClass:overlay ? overlay.className : '',
      overlayMessage:overlay ? String((overlay.querySelector('.project-load-message') || {}).textContent || '') : '',
      socketState:socket ? socket.readyState : null,
      pending:pending ? {generation:pending.generation,src:brief(pending.src)} : null,
      image:img ? {src:brief(img.getAttribute('src')), complete:img.complete, naturalWidth:img.naturalWidth, naturalHeight:img.naturalHeight} : null,
      trace:trace.slice()
    };
  };
  function customSummary(custom) {
    if (Array.isArray(custom)) return custom.map(function(x) {
      return {type:String((x || {}).type || ''), mode:String(((x || {}).message || {}).mode || '')};
    }).slice(0, 20);
    if (custom && typeof custom === 'object') return Object.keys(custom).map(function(type) {
      return {type:type,mode:String((custom[type] || {}).mode || '')};
    }).slice(0, 20);
    return [];
  }
  $(document).on('shiny:message.projectDisplayProbe', function(event) {
    var msg = (event || {}).message || {};
    var custom = customSummary(msg.custom);
    var vals = msg.values && typeof msg.values === 'object' ? msg.values : {};
    var errors = msg.errors && typeof msg.errors === 'object' ? Object.keys(msg.errors) : [];
    var hasPlot = Object.prototype.hasOwnProperty.call(vals, plotId);
    if (custom.length || hasPlot || errors.length) record('shiny-message', {
      custom:custom,hasPlot:hasPlot,plotSrc:brief(hasPlot && vals[plotId] && vals[plotId].src),
      errors:errors.slice(0,10),valueCount:Object.keys(vals).length
    });
  });
  $(document).on('shiny:connected.projectDisplayProbe', function() { record('connected'); });
  $(document).on('shiny:disconnected.projectDisplayProbe', function() { record('disconnected'); });
  window.addEventListener('error', function(event) {
    record('browser-error', {message:brief(event && event.message),
      source:brief(event && event.filename), line:Number(event && event.lineno || 0)});
  });
  window.addEventListener('unhandledrejection', function(event) {
    record('unhandled-rejection', {reason:brief(event && event.reason)});
  });
  function current(token) {
    return pending === token &&
      Number(window.ggplotGuiEditorActivationGeneration || 0) === token.generation;
  }
  function inspect(img, token) {
    record('inspect', {hasToken:!!token, current:!!token && current(token), expected:token ? brief(token.src) : '',
      actual:img ? brief(img.getAttribute('src')) : '', loaded:!!img && img.complete && img.naturalWidth > 0});
    if (!token || !current(token) || !token.src || !img ||
        img.getAttribute('src') !== token.src || !img.complete || img.naturalWidth <= 0) return;
    requestAnimationFrame(function() {
      requestAnimationFrame(function() {
        if (!current(token) || img.getAttribute('src') !== token.src) return;
        record('ready', {generationReady:token.generation});
        pending = null;
        console.info('PROJECT-DISPLAY READY generation=' + token.generation);
        close();
      });
    });
  }
  document.addEventListener('load', function(event) {
    var img = event.target;
    if (img && img.tagName === 'IMG' && img.closest('#' + plotId)) {
      record('img-load', {src:brief(img.getAttribute('src'))});
      inspect(img, pending);
    }
  }, true);
  document.addEventListener('error', function(event) {
    var img = event.target, token = pending;
    if (token && current(token) && img && img.tagName === 'IMG' &&
        img.closest('#' + plotId) && img.getAttribute('src') === token.src) {
      pending = null;
      fail('選択したGraphの画像を読み込めませんでした。アプリを再読み込みしてください。');
    }
  }, true);
  $(document).on('shiny:value.projectDisplay', function(event) {
    var token = pending;
    if (event.name === plotId) record('shiny-value', {hasToken:!!token, validToken:!!token && current(token),
      valueKeys:event.value && typeof event.value === 'object' ? Object.keys(event.value).slice(0, 12) : [],
      src:brief(event.value && event.value.src)});
    if (!token || !current(token) || event.name !== plotId ||
        !event.value || !event.value.src) return;
    token.src = String(event.value.src);
    requestAnimationFrame(function() {
      var output = document.getElementById(plotId);
      inspect(output && output.querySelector('img'), token);
    });
  });
  $(document).on('shiny:error.projectDisplay', function(event) {
    var token = pending;
    if (token && current(token) && event.name === plotId) {
      pending = null;
      fail('選択したGraphの描画に失敗しました。アプリを再読み込みしてください。');
    }
  });
  $(document).on('shiny:disconnected.projectDisplay', function() {
    if (!pending) return;
    pending = null;
    fail('Project表示中に接続が切れました。アプリを再読み込みしてください。');
  });
  return {
    begin: function(message) {
      pending = {generation:Number(message.generation), src:null};
      record('begin', {mode:message && message.mode});
    },
    cancel: function() {
      if (pending) record('cancel');
      pending = null;
    }
  };
};
