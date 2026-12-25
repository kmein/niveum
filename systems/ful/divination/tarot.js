import fs from 'fs';

// every card is there twice, upright and reversed, so this also decides the orientation
function draw(r) {
  var cards = fs.readdirSync(r.variables.tarot_cards);
  r.internalRedirect('/cards/' + cards[Math.floor(Math.random() * cards.length)]);
}

export default { draw };
