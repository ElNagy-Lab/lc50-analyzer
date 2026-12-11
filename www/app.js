/* LC50/LD50 Analyzer - client bridge for the Handsontable grids.
 * Responsibilities:
 *   - render cells (derived values, validation highlighting, tooltips)
 *   - assign stable row IDs before a change reaches the server
 *   - fill down, duplicate rows, clear cells (context menu + Ctrl+D)
 *   - report the selected row IDs to Shiny
 *   - navigate to a row/cell when a validation message is clicked
 */
(function () {
  'use strict';

  var NUM_RE = /^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?$/;
  function parseStrict(v) {
    if (v === null || v === undefined) return null;
    var s = String(v).trim();
    return NUM_RE.test(s) ? Number(s) : null;
  }
  function isInt(x) { return x !== null && Math.abs(x - Math.round(x)) < 1e-9; }
  function isBlank(v) { return v === null || v === undefined || String(v).trim() === ''; }

  function lc50Hot(id) {
    var el = document.getElementById(id);
    if (!el) return null;
    var inst = window.HTMLWidgets && HTMLWidgets.getInstance(el);
    return inst && inst.hot ? inst.hot : null;
  }
  window.lc50Hot = lc50Hot;

  function params(hot) { return (hot.params && hot.params.lc50) || { keys: [], idx: {} }; }
  function flagsOf(hot) { return hot.lc50flags || params(hot).flags || {}; }

  function pad4(n) { return ('000' + n).slice(-4); }
  // Treatment rows carry their ID in column 0; control rows are positional.
  function rowIdAt(hot, row) {
    if (params(hot).table === 'control') return 'C' + pad4(row + 1);
    return (hot.lc50ids && hot.lc50ids[row]) || null;
  }
  window.lc50RowIdAt = rowIdAt;

  var NUMERIC_KEYS = { concentration: 1, total: 1, dead: 1, alive: 1, mortality: 1 };

  window.lc50Renderer = function (instance, td, row, col, prop, value, cp) {
    var p = params(instance);
    var key = p.keys[col];
    if (key === 'alive' || key === 'mortality') {
      var t = parseStrict(instance.getDataAtCell(row, p.idx.total));
      var d = parseStrict(instance.getDataAtCell(row, p.idx.dead));
      var ok = isInt(t) && isInt(d) && t > 0 && d >= 0 && d <= t;
      value = ok ? (key === 'alive' ? String(t - d) : (100 * d / t).toFixed(1)) : '';
    }
    Handsontable.renderers.TextRenderer.call(this, instance, td, row, col, prop, value, cp);
    td.removeAttribute('title');
    if (NUMERIC_KEYS[key]) td.classList.add('htRight', 'lc-num');
    if (key === 'alive' || key === 'mortality') td.classList.add('lc-derived');
    if (key === 'control_label') td.classList.add('lc-id', 'lc-label');
    var id = rowIdAt(instance, row);
    var f = id ? flagsOf(instance)[id] : null;
    if (f) {
      var c = f.cells && f.cells[key];
      if (c) { td.classList.add('lc-cell-' + c.sev); td.title = c.msg; }
      if (col === firstDataCol(instance)) {
        td.classList.add('lc-row-' + f.row);
        var all = [];
        if (f.rowmsg) all.push(f.rowmsg);
        if (f.cells) Object.keys(f.cells).forEach(function (k) { all.push(f.cells[k].msg); });
        td.title = all.join('\n');
      }
    }
    if (instance.lc50focus && instance.lc50focus === id) td.classList.add('lc-focus');
  };

  var seq = 0;
  function newId(hot) {
    var prefix = params(hot).table === 'control' ? 'C' : 'T';
    seq += 1;
    return prefix + 'x' + Date.now().toString(36) + seq.toString(36);
  }

  // Row-level messages are shown on the first visible column.
  function firstDataCol(hot) { return 0; }

  function editableCols(hot) {
    var keys = params(hot).keys, out = [];
    for (var c = 0; c < keys.length; c++) {
      if (['control_label', 'alive', 'mortality'].indexOf(keys[c]) < 0) out.push(c);
    }
    return out;
  }

  function selectedRows(hot) {
    var sel = hot.getSelected() || [], rows = {};
    sel.forEach(function (r) {
      var a = Math.min(r[0], r[2]), b = Math.max(r[0], r[2]);
      for (var i = Math.max(a, 0); i <= b; i++) rows[i] = true;
    });
    return Object.keys(rows).map(Number).sort(function (x, y) { return x - y; });
  }

  window.lc50FillDown = function (hot) {
    var sel = hot.getSelected() || [], eds = editableCols(hot), changes = [];
    sel.forEach(function (r) {
      var r1 = Math.min(r[0], r[2]), r2 = Math.max(r[0], r[2]);
      var c1 = Math.min(r[1], r[3]), c2 = Math.max(r[1], r[3]);
      if (r2 <= r1) return;
      for (var c = c1; c <= c2; c++) {
        if (eds.indexOf(c) < 0) continue;
        var v = hot.getDataAtCell(r1, c);
        for (var i = r1 + 1; i <= r2; i++) changes.push([i, c, v]);
      }
    });
    if (changes.length) hot.setDataAtCell(changes, 'lc50.fillDown');
  };

  window.lc50ClearCells = function (hot) {
    var sel = hot.getSelected() || [], eds = editableCols(hot), changes = [];
    sel.forEach(function (r) {
      for (var i = Math.min(r[0], r[2]); i <= Math.max(r[0], r[2]); i++)
        for (var c = Math.min(r[1], r[3]); c <= Math.max(r[1], r[3]); c++)
          if (eds.indexOf(c) >= 0) changes.push([i, c, '']);
    });
    if (changes.length) hot.setDataAtCell(changes, 'lc50.clear');
  };

  window.lc50ClearRows = function (hot) {
    var eds = editableCols(hot), changes = [];
    selectedRows(hot).forEach(function (i) { eds.forEach(function (c) { changes.push([i, c, '']); }); });
    if (changes.length) hot.setDataAtCell(changes, 'lc50.clearRow');
  };

  window.lc50DuplicateRows = function (hot) {
    var rows = selectedRows(hot);
    if (!rows.length) return;
    var eds = editableCols(hot);
    var copies = rows.map(function (i) { return eds.map(function (c) { return hot.getDataAtCell(i, c); }); });
    var at = rows[rows.length - 1] + 1;
    hot.alter('insert_row', at, copies.length);
    var changes = [];
    copies.forEach(function (vals, j) {
      eds.forEach(function (c, k) { changes.push([at + j, c, vals[k]]); });
    });
    hot.setDataAtCell(changes, 'lc50.duplicate');
  };

  function sendIds(hot) {
    if (!window.Shiny || !Shiny.setInputValue) return;
    // During a paste Handsontable creates rows one at a time, so the ID list
    // can briefly be longer than the row count. Send exactly one ID per row
    // without discarding IDs that belong to rows about to be created.
    var n = hot.countRows();
    while (hot.lc50ids.length < n) hot.lc50ids.push(null);
    var out = hot.lc50ids.slice(0, n);
    Shiny.setInputValue(hot.rootElement.id + '_rowids',
      { token: params(hot).token, ids: out.map(function (v) { return v || ''; }) });
  }

  function sendSelection(hot) {
    if (!window.Shiny || !Shiny.setInputValue) return;
    var ids = selectedRows(hot).map(function (i) { return rowIdAt(hot, i); })
      .filter(function (v) { return !isBlank(v); });
    Shiny.setInputValue(hot.rootElement.id + '_selids', ids, { priority: 'event' });
  }

  window.lc50AttachGrid = function (el, hot) {
    if (!hot) return;
    hot.lc50flags = null;          // flags shipped with this render take over
    hot.lc50focus = null;
    var ids = params(hot).ids || [];
    hot.lc50ids = [];
    for (var i = 0; i < hot.countRows(); i++) hot.lc50ids.push(ids[i] || null);
    if (params(hot).table !== 'control') sendIds(hot);
    if (hot.lc50hooked) { hot.render(); return; }
    hot.lc50hooked = true;

    // Hidden stable row IDs: kept in hot.lc50ids, aligned with the rows,
    // updated on insert/remove, and sent to Shiny with every change.
    hot.addHook('beforeChange', function (changes, source) {
      if (!changes || source === 'loadData' || params(hot).table === 'control') return;
      for (var i = 0; i < changes.length; i++) {
        var ch = changes[i];
        if (!ch || isBlank(ch[3])) continue;
        if (!hot.lc50ids[ch[0]]) hot.lc50ids[ch[0]] = newId(hot);
      }
    });
    hot.addHook('afterCreateRow', function (index, amount) {
      if (params(hot).table === 'control') return;
      var n = hot.countRows();
      if (index >= n - amount) {
        // Rows appended at the end (e.g. a paste past the last row). IDs for
        // these rows may already have been assigned in beforeChange, so only
        // make sure the list has one entry per row.
        while (hot.lc50ids.length < n) hot.lc50ids.push(null);
      } else {
        // Rows inserted in the middle: keep the IDs of the rows that existed
        // before the insert (anything beyond is padding) and open a gap.
        var before = hot.lc50ids.slice(0, n - amount);
        var args = [index, 0];
        for (var i = 0; i < amount; i++) args.push(null);
        Array.prototype.splice.apply(before, args);
        hot.lc50ids = before;
      }
      sendIds(hot);
    });
    hot.addHook('afterRemoveRow', function (index, amount) {
      if (params(hot).table === 'control') return;
      hot.lc50ids.splice(index, amount);
      sendIds(hot);
    });
    hot.addHook('afterChange', function (changes, source) {
      if (params(hot).table !== 'control') sendIds(hot);
    });
    hot.addHook('afterSelectionEnd', function () { sendSelection(hot); });
    hot.addHook('beforeKeyDown', function (e) {
      if ((e.ctrlKey || e.metaKey) && !e.shiftKey && (e.key === 'd' || e.key === 'D')) {
        e.preventDefault();
        Handsontable.dom.stopImmediatePropagation(e);
        window.lc50FillDown(hot);
      }
    });
    hot.render();
  };

  function selectById(m, attempt) {
    var hot = lc50Hot(m.id);
    if (!hot) return;
    var r;
    if (params(hot).table === 'control') {
      r = parseInt(String(m.row_id).replace(/^C/, ''), 10) - 1;
      if (!(r >= 0 && r < hot.countRows())) r = 0;
    } else r = (hot.lc50ids || []).indexOf(m.row_id);
    if (r < 0) {
      if ((attempt || 0) < 15) setTimeout(function () { selectById(m, (attempt || 0) + 1); }, 120);
      return;
    }
    var keys = params(hot).keys, c = Math.max(0, keys.indexOf(m.column || ''));
    hot.lc50focus = m.row_id;
    hot.selectCell(r, c);
    hot.scrollViewportTo(r, c);
    hot.render();
    setTimeout(function () { hot.lc50focus = null; hot.render(); }, 2200);
  }

  function ready() {
    Shiny.addCustomMessageHandler('lc50-flags', function (m) {
      var hot = lc50Hot(m.id);
      if (!hot) return;
      hot.lc50flags = Array.isArray(m.flags) ? {} : m.flags;
      hot.render();
    });
    Shiny.addCustomMessageHandler('lc50-select', function (m) { selectById(m, 0); });
    Shiny.addCustomMessageHandler('lc50-refresh', function (m) {
      var hot = lc50Hot(m.id);
      if (hot) setTimeout(function () { hot.render(); }, 50);
    });
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) ready();
  else document.addEventListener('DOMContentLoaded', function () {
    if (window.Shiny) ready();
  });

  // Grids inside hidden tabs need a refresh when the tab is shown.
  document.addEventListener('shown.bs.tab', function () {
    document.querySelectorAll('.rhandsontable').forEach(function (el) {
      var hot = lc50Hot(el.id);
      if (hot) hot.render();
    });
  });
})();
