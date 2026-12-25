// hexagram values in king wen order, the bottom line as the highest bit
var KING_WEN = [
  0b111111,
  0b000000,
  0b100010,
  0b010001,
  0b111010,
  0b010111,
  0b010000,
  0b000010,
  0b111011,
  0b110111,
  0b111000,
  0b000111,
  0b101111,
  0b111101,
  0b001000,
  0b000100,
  0b100110,
  0b011001,
  0b110000,
  0b000011,
  0b100101,
  0b101001,
  0b000001,
  0b100000,
  0b100111,
  0b111001,
  0b100001,
  0b011110,
  0b010010,
  0b101101,
  0b001110,
  0b011100,
  0b001111,
  0b111100,
  0b000101,
  0b101000,
  0b101011,
  0b110101,
  0b001010,
  0b010100,
  0b110001,
  0b100011,
  0b111110,
  0b011111,
  0b000110,
  0b011000,
  0b010110,
  0b011010,
  0b101110,
  0b011101,
  0b100100,
  0b001001,
  0b001011,
  0b110100,
  0b101100,
  0b001101,
  0b011011,
  0b110110,
  0b010011,
  0b110010,
  0b110011,
  0b001100,
  0b101010,
  0b010101,
];

var SYMBOLS = {
  6: '───x───',
  7: '───────',
  8: '─── ───',
  9: '───o───',
};

// three-coin probabilities: 6, 7, 8, 9 come up 1, 5, 7, 3 times in 16
function cast() {
  var lines = [];
  for (var i = 0; i < 6; i++) {
    var n = Math.random() * 16;
    lines.push(n < 1 ? 6 : n < 6 ? 7 : n < 13 ? 8 : 9);
  }
  return lines;
}

function render(lines) {
  var binary = lines.map((l) => l % 2).join('');
  var number = KING_WEN.indexOf(parseInt(binary, 2)) + 1;
  return [
    'HEXAGRAM ' + number + ' ' + String.fromCodePoint(0x4dc0 + number - 1),
    'Binary: ' + binary,
    'Lines (bottom → top): ' + lines.join(' '),
    '┌─────────┐',
  ]
    .concat(lines.slice().reverse().map((l) => '│ ' + SYMBOLS[l] + ' │'))
    .concat(['└─────────┘'])
    .join('\n');
}

function reading(lines) {
  var result = render(lines);
  if (lines.some((l) => l == 6 || l == 9)) {
    result += '\n' + render(lines.map((l) => (l == 9 ? 8 : l == 6 ? 7 : l)));
  }
  return '<pre>' + result + '</pre>';
}

function hexagram(r) {
  r.headersOut['Content-Type'] = 'text/html; charset=utf-8';
  r.headersOut['Cache-Control'] = 'no-store';
  r.return(200, reading(cast()));
}

export default { hexagram, reading };
