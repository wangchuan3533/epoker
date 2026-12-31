const RANKS = ['2', '3', '4', '5', '6', '7', '8', '9', 'T', 'J', 'Q', 'K', 'A']
const SUITS = ['♥', '♠', '♦', '♣']
const SUIT_KEYS = ['h', 's', 'd', 'c']

function rankOf(card) {
  return card % 13
}

function suitOf(card) {
  return Math.floor(card / 13)
}

function isRed(card) {
  const suit = suitOf(card)
  return suit === 0 || suit === 2
}

function cardLabel(card) {
  return `${RANKS[rankOf(card)]}${SUIT_KEYS[suitOf(card)]}`
}

function freshDeck() {
  const deck = []
  for (let i = 0; i < 52; i++) deck.push(i)
  for (let i = deck.length - 1; i > 0; i--) {
    const j = Math.floor(Math.random() * (i + 1))
    ;[deck[i], deck[j]] = [deck[j], deck[i]]
  }
  return deck
}

module.exports = {
  RANKS,
  SUITS,
  SUIT_KEYS,
  rankOf,
  suitOf,
  isRed,
  cardLabel,
  freshDeck,
}
