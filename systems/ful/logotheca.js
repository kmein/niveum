// `logotheca` is quotes.json, preloaded by nginx
function random(r) {
  var quotes = logotheca.quotes;
  r.headersOut['Content-Type'] = 'application/json; charset=utf-8';
  r.headersOut['Cache-Control'] = 'no-store';
  r.return(200, JSON.stringify(quotes[Math.floor(Math.random() * quotes.length)]));
}

export default { random };
