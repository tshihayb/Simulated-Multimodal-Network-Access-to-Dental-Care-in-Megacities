/**
 * Supplementary Appendix Table 1: asks Google Maps for each request of a Google Sheet (Google Apps Script, in the sheet's
 * Extensions > Apps Script). Google Maps' answers are not deposited; a reader who wants to repeat the comparison runs this script.
 *
 * For each row of the sheet "check" (made from google_sheet_homes_walks_transfers.csv or google_sheet_clinic_drives.csv, written by
 * 01_make_request_sheets.R) it asks Google Maps for directions between the row's two points, by car or on foot (its "mode"), with
 * alternative routes, and records: the distance (metres) and time (seconds) of the first route Google offers and of the shortest of its
 * routes, how many routes it offered and all their distances, where Google started and ended the first route, and that route's line
 * (encoded polyline). It uses Apps Script's built-in Maps service: no key and no billing. Nothing is sent anywhere except Google's own
 * Maps service. A Google Workspace account may ask for 10,000 directions a day, a personal account 1,000.
 *
 * Run runCheck once (this is when Google asks for permission), then installCheckTrigger once: it then runs by itself every 5 minutes,
 * about 4.5 minutes each time, and switches its timer off when every row has an answer. progress shows how far it has got.
 * If Google's daily limit is reached, it stops and carries on by itself when the limit resets (leave the timer on). Google may give its
 * limit as the answer OVER_QUERY_LIMIT instead of an error: such an answer also stops the run, and the row stays to be asked.
 * retryErrors clears the rows that met an error or a limit answer (OVER_QUERY_LIMIT, OVER_DAILY_LIMIT, UNKNOWN_ERROR), so they are
 * asked again. The requests of the article were asked with this script; the stop at a limit answer was added after the first runs and
 * changes nothing when the limit is not reached. When every row has an answer, download the sheet (File > Download > Microsoft Excel)
 * and put the file in the folder the comparison script reads (03_compare_with_google.R).
 */
var SHEET = 'check';
var TIME_BUDGET_MS = 4.5 * 60 * 1000;   // Apps Script stops any run at 6 minutes
var PAUSE_MS = 100;
var FLUSH_EVERY = 25;                   // rows written to the sheet at a time
var OUT_COLS = ['google_first_m', 'google_min_m', 'google_first_s', 'google_min_s', 'n_routes', 'all_routes_m',
                'g_start_lat', 'g_start_lon', 'g_end_lat', 'g_end_lon', 'status', 'checked_at', 'polyline'];
var LIMIT_ANSWERS = ['OVER_QUERY_LIMIT', 'OVER_DAILY_LIMIT'];   // Google's limit given as an answer: stop now, ask the row later
var RETRY_ANSWERS = LIMIT_ANSWERS.concat(['UNKNOWN_ERROR']);  // cleared by retryErrors, with the rows that met an error

function runCheck() {
  var lock = LockService.getScriptLock();
  if (!lock.tryLock(1000)) return;      // the previous run is still going
  try {
    var r = processCheck_(Date.now());
    if (r === 'done') { removeCheckTrigger(); toast_('Every row has an answer and the timer is off. Download the sheet: File > Download > Microsoft Excel (.xlsx).'); }
    else if (r === 'quota') toast_("Google's daily limit is reached. It carries on by itself when the limit resets: leave the timer on.");
    else toast_('This run is done. It carries on every 5 minutes once the timer is on (installCheckTrigger).');
  } finally { lock.releaseLock(); }
}

function processCheck_(start) {
  var sh = SpreadsheetApp.getActive().getSheetByName(SHEET);
  if (!sh) throw new Error('There is no sheet (tab) named "' + SHEET + '". Rename the imported tab to ' + SHEET + '.');
  var c = ensureColumns_(sh), n = sh.getLastRow() - 1;
  if (n < 1) return 'done';
  var ix = {}, need = ['mode', 'origin_lat', 'origin_lon', 'dest_lat', 'dest_lon'], width = 0;
  need.forEach(function (k) { ix[k] = c.header.indexOf(k); if (ix[k] < 0) throw new Error('The sheet has no column "' + k + '".'); width = Math.max(width, ix[k] + 1); });
  var inp = sh.getRange(2, 1, n, width).getValues(), st = sh.getRange(2, c.status + 1, n, 1).getValues();
  var buf = [], at = -1;
  var flush = function () { if (buf.length) { sh.getRange(at + 2, c.first + 1, buf.length, OUT_COLS.length).setValues(buf); buf = []; at = -1; } };
  for (var r = 0; r < n; r++) {
    if (String(st[r][0]) !== '') continue;
    if (Date.now() - start > TIME_BUDGET_MS) { flush(); return 'more'; }
    var out = ask_(inp[r], ix);
    if (out === 'quota') { flush(); return 'quota'; }
    if (at >= 0 && r !== at + buf.length) flush();
    if (at < 0) at = r;
    buf.push(out);
    if (buf.length >= FLUSH_EVERY) flush();
    Utilities.sleep(PAUSE_MS);
  }
  flush();
  return 'done';
}

function ask_(row, ix) {
  var mode = String(row[ix.mode]).toLowerCase().trim();
  if (mode !== 'driving' && mode !== 'walking') return blank_('BAD_MODE: ' + mode);
  try {
    var res = Maps.newDirectionFinder()
      .setOrigin(Number(row[ix.origin_lat]), Number(row[ix.origin_lon]))
      .setDestination(Number(row[ix.dest_lat]), Number(row[ix.dest_lon]))
      .setMode(mode === 'walking' ? Maps.DirectionFinder.Mode.WALKING : Maps.DirectionFinder.Mode.DRIVING)
      .setAlternatives(true).setRegion('sa').setLanguage('en').getDirections();
    if (res && LIMIT_ANSWERS.indexOf(String(res.status)) >= 0) return 'quota';
    if (!res || res.status !== 'OK' || !res.routes || !res.routes.length) return blank_((res && res.status) || 'NO_RESULT');
    var sum = function (rt, f) { return rt.legs.reduce(function (s, l) { return s + l[f].value; }, 0); };
    var d = res.routes.map(function (rt) { return sum(rt, 'distance'); }), t = res.routes.map(function (rt) { return sum(rt, 'duration'); });
    var k = d.indexOf(Math.min.apply(null, d)), r0 = res.routes[0], a = r0.legs[0].start_location, b = r0.legs[r0.legs.length - 1].end_location;
    return [d[0], d[k], t[0], t[k], d.length, d.join(';'), a.lat, a.lng, b.lat, b.lng, 'OK', new Date(),
            (r0.overview_polyline && r0.overview_polyline.points) || ''];
  } catch (e) {
    var m = String(e);
    if (m.indexOf('too many times') >= 0 || m.indexOf('OVER_QUERY_LIMIT') >= 0) return 'quota';
    return blank_('ERROR: ' + m.slice(0, 120));
  }
}

function blank_(status) { return ['', '', '', '', 0, '', '', '', '', '', status, new Date(), '']; }

function ensureColumns_(sh) {
  var last = sh.getLastColumn(), h = sh.getRange(1, 1, 1, last).getValues()[0].map(String), first = h.indexOf(OUT_COLS[0]);
  if (first < 0) {
    first = last;
    if (sh.getMaxColumns() < first + OUT_COLS.length) sh.insertColumnsAfter(sh.getMaxColumns(), first + OUT_COLS.length - sh.getMaxColumns());
    sh.getRange(1, first + 1, 1, OUT_COLS.length).setValues([OUT_COLS]); h = h.concat(OUT_COLS);
  }
  return { header: h, first: first, status: first + OUT_COLS.indexOf('status') };
}

function progress() {
  var sh = SpreadsheetApp.getActive().getSheetByName(SHEET), c = ensureColumns_(sh), n = sh.getLastRow() - 1;
  var ok = 0, other = 0, left = 0;
  sh.getRange(2, c.status + 1, n, 1).getValues().forEach(function (r) { var s = String(r[0]); if (s === '') left++; else if (s === 'OK') ok++; else other++; });
  var msg = n + ' rows: ' + ok + ' answered OK, ' + other + ' with another answer, ' + left + ' still to ask.';
  Logger.log(msg); toast_(msg);
}

// Rows that failed with an error or met Google's limit (not those where Google found no route) are asked again at the next run.
function retryErrors() {
  var sh = SpreadsheetApp.getActive().getSheetByName(SHEET), c = ensureColumns_(sh), n = sh.getLastRow() - 1;
  var rg = sh.getRange(2, c.status + 1, n, 1), st = rg.getValues(), k = 0;
  st.forEach(function (r) { var s = String(r[0]); if (s.indexOf('ERROR') === 0 || RETRY_ANSWERS.indexOf(s) >= 0) { r[0] = ''; k++; } });
  if (k) rg.setValues(st);
  var msg = k + ' rows with an error or a limit answer will be asked again.';
  Logger.log(msg); toast_(msg);
}

function toast_(msg) { try { SpreadsheetApp.getActive().toast(msg, 'Google Maps check', 10); } catch (e) { Logger.log(msg); } }

function installCheckTrigger() { removeCheckTrigger(); ScriptApp.newTrigger('runCheck').timeBased().everyMinutes(5).create(); toast_('Timer on: it runs every 5 minutes.'); }
function removeCheckTrigger() { ScriptApp.getProjectTriggers().forEach(function (t) { if (t.getHandlerFunction() === 'runCheck') ScriptApp.deleteTrigger(t); }); }
