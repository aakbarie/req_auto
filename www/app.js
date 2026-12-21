// Keyboard and focus for the intake: one thing per screen, no mouse needed.
//   return            continue (in a single-line field or on a choice screen)
//   cmd/ctrl+return   continue from a text area
//   1-9               pick that choice
(function () {
  var isMac = /Mac|iPhone|iPad/.test(navigator.platform || navigator.userAgent);

  function wizard() { return document.querySelector('.intake-page .wizard'); }
  function primary() { var w = wizard(); return w && w.querySelector('[data-primary]'); }
  function inTab(el) { var pane = el && el.closest('.tab-pane'); return !pane || pane.classList.contains('active'); }

  // Shiny holds typed text for 250 ms before sending it. A 'change' event
  // sends it now, so the button never arrives before the words do.
  function flushThenClick(b) {
    var w = wizard();
    if (w) w.querySelectorAll('textarea, input[type=text]').forEach(function (el) { $(el).trigger('change'); });
    setTimeout(function () { b.click(); }, 0);
  }
  function focusAtEnd(el) {
    el.focus({ preventScroll: true });
    if (typeof el.setSelectionRange === 'function' && typeof el.value === 'string') {
      try { el.setSelectionRange(el.value.length, el.value.length); } catch (err) { /* not a text field */ }
    }
  }

  document.addEventListener('keydown', function (e) {
    var w = wizard();
    if (!w || !inTab(w)) return;
    var t = e.target;
    var tag = (t.tagName || '').toLowerCase();
    var typing = tag === 'textarea' || (tag === 'input' && /^(text|search|email|)$/.test(t.type || ''));

    if (e.key === 'Enter') {
      if (tag === 'textarea' && !(e.metaKey || e.ctrlKey)) return;
      if (tag === 'button' || tag === 'a' || tag === 'select') return;
      var b = primary();
      if (b) { e.preventDefault(); flushThenClick(b); }
      return;
    }
    if (!typing && !e.metaKey && !e.ctrlKey && !e.altKey && /^[1-9]$/.test(e.key)) {
      var opts = w.querySelectorAll('.choice-tiles input[type=radio], .choice-tiles input[type=checkbox]');
      var o = opts[parseInt(e.key, 10) - 1];
      if (o) { e.preventDefault(); o.click(); o.focus({ preventScroll: true }); }
    }
  });

  // Each new screen: scroll to the top and put the cursor where the answer goes.
  $(document).on('shiny:value', function (e) {
    if (!/step_ui$/.test(e.name)) return;
    setTimeout(function () {
      var w = wizard();
      if (!w) return;
      window.scrollTo(0, 0);
      if (!isMac) w.querySelectorAll('kbd.mod').forEach(function (k) { k.textContent = 'Ctrl'; });
      // After an error, go to the first empty field; otherwise the first field.
      var fields = Array.prototype.slice.call(w.querySelectorAll('textarea, input[type=text]'));
      var empty = fields.filter(function (f) { return !f.value.trim(); })[0];
      var field = w.querySelector('.wizard-errors') && empty ? empty : fields[0];
      var choice = w.querySelector('.choice-tiles input:checked') || w.querySelector('.choice-tiles input');
      var target = field || choice;
      if (target && inTab(w)) focusAtEnd(target);
    }, 30);
  });

  // Once the person starts fixing what an error named, fade the error away.
  // The server checks again on the next Continue.
  function clearErrors(e) {
    var w = e.target && e.target.closest && e.target.closest('.wizard');
    var box = w && w.querySelector('.wizard-errors');
    if (box) box.classList.add('cleared');
  }
  document.addEventListener('input', clearErrors, true);
  document.addEventListener('change', clearErrors, true);

  // When the intake tab opens, focus its first field.
  $(document).on('shown.bs.tab', function (e) {
    if (!e.target || e.target.getAttribute('data-value') !== 'intake') return;
    var w = wizard();
    var f = w && w.querySelector('textarea, input[type=text], .choice-tiles input');
    if (f) f.focus({ preventScroll: true });
  });
})();
