const {rankOf, suitOf} = require('./cards')

const HAND_NAMES = [
  '高牌',
  '一对',
  '两对',
  '三条',
  '顺子',
  '同花',
  '葫芦',
  '四条',
  '同花顺',
  '皇家同花顺',
]

function combinations(cards, k) {
  const out = []
  const n = cards.length
  const idx = Array.from({length: k}, (_, i) => i)
  while (true) {
    out.push(idx.map(i => cards[i]))
    let i = k - 1
    while (i >= 0 && idx[i] === n - k + i) i--
    if (i < 0) break
    idx[i]++
    for (let j = i + 1; j < k; j++) idx[j] = idx[j - 1] + 1
  }
  return out
}

function straightHigh(ranksDescUnique) {
  const ranks = ranksDescUnique.slice()
  if (ranks.includes(12)) ranks.push(-1) // ace can play low
  let run = 1
  for (let i = 1; i < ranks.length; i++) {
    if (ranks[i] === ranks[i - 1] - 1) {
      run++
      if (run >= 5) return ranks[i] + 4
    } else if (ranks[i] !== ranks[i - 1]) {
      run = 1
    }
  }
  return null
}

function evaluateFive(cards) {
  const ranks = cards.map(rankOf).sort((a, b) => b - a)
  const suits = cards.map(suitOf)
  const flush = suits.every(s => s === suits[0])
  const counts = Array(13).fill(0)
  ranks.forEach(r => { counts[r]++ })
  const byCount = []
  for (let r = 12; r >= 0; r--) {
    if (counts[r]) byCount.push({rank: r, count: counts[r]})
  }
  byCount.sort((a, b) => b.count - a.count || b.rank - a.rank)
  const unique = [...new Set(ranks)]
  const highStraight = straightHigh(unique)
  const isStraight = highStraight !== null

  let category
  let kickers
  if (flush && isStraight) {
    category = highStraight === 12 ? 9 : 8
    kickers = [highStraight]
  } else if (byCount[0].count === 4) {
    category = 7
    kickers = [byCount[0].rank, byCount[1].rank]
  } else if (byCount[0].count === 3 && byCount[1].count === 2) {
    category = 6
    kickers = [byCount[0].rank, byCount[1].rank]
  } else if (flush) {
    category = 5
    kickers = ranks
  } else if (isStraight) {
    category = 4
    kickers = [highStraight]
  } else if (byCount[0].count === 3) {
    category = 3
    kickers = [byCount[0].rank, ...byCount.slice(1).map(x => x.rank)]
  } else if (byCount[0].count === 2 && byCount[1].count === 2) {
    const highPair = Math.max(byCount[0].rank, byCount[1].rank)
    const lowPair = Math.min(byCount[0].rank, byCount[1].rank)
    category = 2
    kickers = [highPair, lowPair, byCount[2].rank]
  } else if (byCount[0].count === 2) {
    category = 1
    kickers = [byCount[0].rank, ...byCount.slice(1).map(x => x.rank)]
  } else {
    category = 0
    kickers = ranks
  }

  const score = [category, ...kickers]
  return {
    score,
    category,
    name: HAND_NAMES[category],
    cards,
  }
}

function compareScore(a, b) {
  const n = Math.max(a.length, b.length)
  for (let i = 0; i < n; i++) {
    const d = (a[i] || 0) - (b[i] || 0)
    if (d) return d
  }
  return 0
}

function evaluate(cards) {
  if (cards.length < 5) {
    throw new Error('need at least 5 cards')
  }
  let best = null
  for (const five of combinations(cards, 5)) {
    const value = evaluateFive(five)
    if (!best || compareScore(value.score, best.score) > 0) best = value
  }
  return best
}

function compareHands(a, b) {
  return compareScore(evaluate(a).score, evaluate(b).score)
}

module.exports = {
  HAND_NAMES,
  evaluate,
  evaluateFive,
  compareHands,
  compareScore,
}
