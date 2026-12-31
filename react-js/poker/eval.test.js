const assert = require('assert')
const {evaluate, compareHands} = require('./eval')

// card = suit * 13 + rank, rank 0=2 ... 12=A
// suits: 0 hearts, 1 spades, 2 diamonds, 3 clubs
const C = {
  Ah: 12, Kh: 11, Qh: 10, Jh: 9, Th: 8, twoh: 0,
  As: 25, Ks: 24, Qs: 23, Js: 22, Ts: 21,
  Ad: 38, Kd: 37, Qd: 36,
  Ac: 51, Kc: 50, Qc: 49, Jc: 48,
  twoC: 39, threeD: 27, fourS: 15, fiveH: 3,
}

assert.strictEqual(evaluate([C.Ah, C.Kh, C.Qh, C.Jh, C.Th]).name, '皇家同花顺')
assert.strictEqual(evaluate([C.Ah, C.Kh, C.Qh, C.Jh, C.Th, C.twoC, C.threeD]).name, '皇家同花顺')
assert.ok(compareHands(
  [C.Ah, C.Kh, C.Qh, C.Jh, C.Th],
  [C.As, C.Ks, C.Qs, C.Js, C.twoC]
) > 0)
assert.strictEqual(evaluate([C.Ah, C.Ad, C.Ac, C.As, C.Kh]).name, '四条')
assert.strictEqual(evaluate([C.Ah, C.Ad, C.Ac, C.Kh, C.Kd]).name, '葫芦')
assert.strictEqual(evaluate([C.Ah, C.Kh, C.Qh, C.Jh, C.twoh]).name, '同花')
assert.strictEqual(evaluate([C.Ah, C.Kh, C.Qd, C.Jh, C.Ts]).name, '顺子')
assert.strictEqual(evaluate([C.Ah, C.twoh, C.threeD, C.fourS, C.fiveH]).name, '顺子')
assert.strictEqual(evaluate([C.Ah, C.Ad, C.Ac, C.Kh, C.Qd]).name, '三条')
assert.strictEqual(evaluate([C.Ah, C.Ad, C.Kh, C.Kd, C.Qc]).name, '两对')
assert.strictEqual(evaluate([C.Ah, C.Ad, C.Kh, C.Qd, C.Jc]).name, '一对')
assert.strictEqual(evaluate([C.Ah, C.Kd, C.Qc, C.Js, C.twoh]).name, '高牌')
assert.ok(compareHands(
  [C.Ah, C.Ad, C.Kh, C.Qd, C.Jc],
  [C.Kh, C.Kd, C.Ah, C.Qd, C.Jc]
) > 0)

console.log('eval tests passed')
