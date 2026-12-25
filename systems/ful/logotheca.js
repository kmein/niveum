import fs from 'fs';

// quotes.json is copied by hand, so nginx must not depend on it: it is parsed into the
// shared dict on the first request after it changed, one entry per quote
function random(r) {
  var dict = ngx.shared.logotheca;
  var path = r.variables.document_root + '/quotes.json';
  try {
    var mtime = String(fs.statSync(path).mtimeMs);
    if (dict.get('mtime') !== mtime) {
      var quotes = JSON.parse(fs.readFileSync(path, 'utf8')).quotes;
      dict.clear();
      quotes.forEach(function (q, i) { dict.set(String(i), JSON.stringify(q)); });
      dict.set('count', String(quotes.length));
      dict.set('mtime', mtime);
    }
    var quote = dict.get(String(Math.floor(Math.random() * Number(dict.get('count')))));
  } catch (e) {
    r.error(e);
  }
  // also undefined while another worker refills the dict
  if (!quote) {
    r.return(503);
    return;
  }
  r.headersOut['Content-Type'] = 'application/json; charset=utf-8';
  r.headersOut['Cache-Control'] = 'no-store';
  r.return(200, quote);
}

export default { random };
