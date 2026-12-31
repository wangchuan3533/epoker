const {freshDeck} = require('./cards')
const {evaluate, compareScore} = require('./eval')

const MAX_SEATS = 6
const BUY_IN = 2000
const SMALL_BLIND = 10
const BIG_BLIND = 20
const BOT_DELAY_MS = 700
const NEXT_HAND_MS = 4500

const BOT_NAMES = ['电脑·阿凯', '电脑·小美', '电脑·老周', '电脑·阿宁', '电脑·小夏']

function clone(value) {
  return JSON.parse(JSON.stringify(value))
}

class PokerTable {
  constructor(id, {onBroadcast, onEmpty, practiceBots = true} = {}) {
    this.id = id
    this.onBroadcast = onBroadcast || (() => {})
    this.onEmpty = onEmpty || (() => {})
    this.practiceBots = practiceBots
    this.seats = Array(MAX_SEATS).fill(null)
    this.button = 0
    this.street = 'waiting'
    this.board = []
    this.deck = []
    this.pot = 0
    this.currentBet = 0
    this.minRaise = BIG_BLIND
    this.toAct = null
    this.handId = 0
    this.result = null
    this.log = []
    this.acted = new Set()
    this.timers = []
    this.sbSeat = null
    this.bbSeat = null
  }

  later(fn, ms) {
    const t = setTimeout(fn, ms)
    this.timers.push(t)
    return t
  }

  clearTimers() {
    this.timers.forEach(clearTimeout)
    this.timers = []
  }

  seatedPlayers() {
    return this.seats.filter(Boolean)
  }

  humanCount() {
    return this.seatedPlayers().filter(p => !p.isBot).length
  }

  occupiedIndexes() {
    return this.seats.map((p, i) => (p ? i : null)).filter(i => i !== null)
  }

  nextOccupied(from, predicate = () => true) {
    for (let step = 1; step <= MAX_SEATS; step++) {
      const i = (from + step) % MAX_SEATS
      const p = this.seats[i]
      if (p && predicate(p, i)) return i
    }
    return null
  }

  findSeat(playerId) {
    return this.seats.findIndex(p => p && p.id === playerId)
  }

  addLog(text) {
    this.log = [...this.log.slice(-11), text]
  }

  sit(player) {
    if (this.findSeat(player.id) >= 0) return this.findSeat(player.id)
    const seat = this.seats.findIndex(s => !s)
    if (seat < 0) throw new Error('牌桌已满')
    const chips = Math.min(player.chips, BUY_IN)
    if (chips < BIG_BLIND) throw new Error('筹码不足，无法入座')
    player.chips -= chips
    this.seats[seat] = {
      id: player.id,
      name: player.name,
      chips,
      bet: 0,
      contrib: 0,
      cards: [],
      folded: false,
      allIn: false,
      isBot: !!player.isBot,
      lastAction: '',
      sittingOut: false,
    }
    this.addLog(`${player.name} 入座`)
    this.broadcast()
    this.maybeStart()
    if (!player.isBot) this.ensurePracticeBots()
    return seat
  }

  ensurePracticeBots() {
    if (!this.practiceBots || this.humanCount() === 0) return
    while (this.seatedPlayers().length < 3 && this.seats.some(s => !s)) {
      const name = BOT_NAMES[this.seatedPlayers().length % BOT_NAMES.length]
      this.sit({
        id: `bot-${this.id}-${name}-${Math.random().toString(16).slice(2, 6)}`,
        name,
        chips: BUY_IN,
        isBot: true,
      })
    }
  }

  leave(playerId) {
    const seat = this.findSeat(playerId)
    if (seat < 0) return 0
    const player = this.seats[seat]
    const cash = player.chips + (this.street === 'waiting' || this.street === 'showdown' || this.street === 'finished' ? 0 : player.bet)
    this.addLog(`${player.name} 离开`)
    this.seats[seat] = null
    if (this.toAct === seat) this.toAct = null
    if (this.humanCount() === 0) {
      this.clearTimers()
      this.seats = Array(MAX_SEATS).fill(null)
      this.street = 'waiting'
      this.board = []
      this.pot = 0
      this.result = null
      this.onEmpty(this.id)
      return cash
    }
    if (this.street !== 'waiting' && this.street !== 'showdown' && this.street !== 'finished') {
      const live = this.livePlayers()
      if (live.length <= 1) this.finishByFold()
      else if (this.toAct === null) this.advanceStreetOrShowdown()
    }
    this.broadcast()
    this.maybeStart()
    return cash
  }

  livePlayers() {
    return this.seatedPlayers().filter(p => !p.folded && p.cards.length)
  }

  canAct(player) {
    return player && !player.folded && !player.allIn && player.cards.length
  }

  maybeStart() {
    if (this.street !== 'waiting') return
    const ready = this.seatedPlayers().filter(p => p.chips >= BIG_BLIND)
    if (ready.length < 2) {
      this.broadcast()
      return
    }
    this.later(() => this.startHand(), 600)
  }

  startHand() {
    if (this.street !== 'waiting') return
    const readyIdx = this.occupiedIndexes().filter(i => this.seats[i].chips >= BIG_BLIND)
    if (readyIdx.length < 2) return

    this.clearTimers()
    this.handId += 1
    this.street = 'preflop'
    this.board = []
    this.deck = freshDeck()
    this.pot = 0
    this.currentBet = 0
    this.minRaise = BIG_BLIND
    this.result = null
    this.acted = new Set()
    this.log = []

    this.seatedPlayers().forEach(p => {
      p.bet = 0
      p.contrib = 0
      p.cards = []
      p.folded = p.chips < BIG_BLIND
      p.allIn = false
      p.lastAction = p.folded ? '筹码不足' : ''
      p.sittingOut = p.folded
    })

    if (!readyIdx.includes(this.button)) {
      this.button = readyIdx[0]
    } else {
      this.button = this.nextOccupied(this.button, p => p.chips >= BIG_BLIND)
    }

    const headsUp = readyIdx.length === 2
    this.sbSeat = headsUp ? this.button : this.nextOccupied(this.button, p => p.chips >= BIG_BLIND)
    this.bbSeat = this.nextOccupied(this.sbSeat, p => p.chips >= BIG_BLIND)

    this.postBlind(this.sbSeat, SMALL_BLIND, '小盲')
    this.postBlind(this.bbSeat, BIG_BLIND, '大盲')
    this.currentBet = Math.max(...this.seatedPlayers().map(p => p.bet))

    readyIdx.forEach(i => {
      this.seats[i].cards = [this.deck.pop(), this.deck.pop()]
    })

    const first = headsUp
      ? this.sbSeat
      : this.nextOccupied(this.bbSeat, p => this.canAct(p))
    this.toAct = first
    this.addLog('新的一手开始')
    this.broadcast()
    this.scheduleBot()
  }

  postBlind(seat, amount, label) {
    const p = this.seats[seat]
    const put = Math.min(amount, p.chips)
    p.chips -= put
    p.bet += put
    p.contrib += put
    this.pot += put
    if (p.chips === 0) p.allIn = true
    p.lastAction = label
    this.addLog(`${p.name} 下${label} ${put}`)
  }

  scheduleBot() {
    const seat = this.toAct
    const player = seat === null ? null : this.seats[seat]
    if (!player || !player.isBot || !this.canAct(player)) return
    this.later(() => {
      if (this.toAct !== seat) return
      this.botAct(seat)
    }, BOT_DELAY_MS)
  }

  botAct(seat) {
    const p = this.seats[seat]
    if (!this.canAct(p)) return
    const toCall = this.currentBet - p.bet
    const strength = this.estimateStrength(p)
    const roll = Math.random()
    try {
      if (toCall === 0) {
        if (strength > 0.72 && roll > 0.35) {
          const raiseTo = Math.min(p.bet + p.chips, this.currentBet + Math.max(this.minRaise, Math.round(this.pot * 0.6)))
          this.act(p.id, 'raise', raiseTo)
        } else {
          this.act(p.id, 'check')
        }
      } else if (toCall >= p.chips) {
        if (strength > 0.55 || roll > 0.7) this.act(p.id, 'call')
        else this.act(p.id, 'fold')
      } else if (strength < 0.32 && toCall > BIG_BLIND && roll > 0.25) {
        this.act(p.id, 'fold')
      } else if (strength > 0.78 && roll > 0.4) {
        const raiseTo = Math.min(p.bet + p.chips, this.currentBet + Math.max(this.minRaise, Math.round(this.pot * 0.5)))
        this.act(p.id, 'raise', raiseTo)
      } else {
        this.act(p.id, 'call')
      }
    } catch (err) {
      try { this.act(p.id, toCall === 0 ? 'check' : 'fold') } catch (_) {}
    }
  }

  estimateStrength(player) {
    const cards = player.cards.concat(this.board)
    if (cards.length < 5) {
      const ranks = player.cards.map(c => c % 13)
      const pair = ranks[0] === ranks[1]
      const high = Math.max(...ranks)
      const suited = Math.floor(player.cards[0] / 13) === Math.floor(player.cards[1] / 13)
      return (pair ? 0.7 : 0.25) + high / 40 + (suited ? 0.05 : 0)
    }
    const value = evaluate(cards)
    return Math.min(0.98, 0.18 + value.category * 0.1)
  }

  act(playerId, action, amount) {
    const seat = this.findSeat(playerId)
    if (seat < 0) throw new Error('你不在牌桌上')
    if (this.toAct !== seat) throw new Error('还没轮到你行动')
    const p = this.seats[seat]
    if (!this.canAct(p)) throw new Error('现在不能行动')

    const toCall = this.currentBet - p.bet

    if (action === 'fold') {
      p.folded = true
      p.lastAction = '弃牌'
      this.addLog(`${p.name} 弃牌`)
    } else if (action === 'check') {
      if (toCall > 0) throw new Error('当前不能过牌')
      p.lastAction = '过牌'
      this.addLog(`${p.name} 过牌`)
    } else if (action === 'call') {
      if (toCall <= 0) throw new Error('当前无需跟注')
      this.putChips(p, toCall)
      p.lastAction = p.allIn ? '全下' : `跟注 ${Math.min(toCall, p.bet)}`
      this.addLog(`${p.name} ${p.lastAction}`)
    } else if (action === 'allin') {
      this.putChips(p, p.chips)
      if (p.bet > this.currentBet) {
        const raised = p.bet - this.currentBet
        if (raised >= this.minRaise) this.minRaise = raised
        this.currentBet = p.bet
        this.acted = new Set([p.id])
      }
      p.lastAction = '全下'
      this.addLog(`${p.name} 全下 ${p.bet}`)
    } else if (action === 'raise') {
      const raiseTo = Number(amount)
      if (!Number.isFinite(raiseTo)) throw new Error('加注金额无效')
      const maxTo = p.bet + p.chips
      const minTo = Math.min(maxTo, this.currentBet + this.minRaise)
      if (raiseTo > maxTo) throw new Error('筹码不足')
      if (raiseTo < minTo) throw new Error(`最少加注到 ${minTo}`)
      const need = raiseTo - p.bet
      this.putChips(p, need)
      if (p.bet > this.currentBet) {
        const raised = p.bet - this.currentBet
        if (raised >= this.minRaise) this.minRaise = raised
        this.currentBet = p.bet
        this.acted = new Set()
      }
      p.lastAction = p.allIn ? '全下' : `加注到 ${p.bet}`
      this.addLog(`${p.name} ${p.lastAction}`)
    } else {
      throw new Error('未知操作')
    }

    this.acted.add(p.id)
    this.afterAction()
  }

  putChips(player, amount) {
    const put = Math.min(amount, player.chips)
    player.chips -= put
    player.bet += put
    player.contrib += put
    this.pot += put
    if (player.chips === 0) player.allIn = true
    return put
  }

  afterAction() {
    const live = this.livePlayers()
    if (live.length <= 1) {
      this.finishByFold()
      return
    }
    if (this.bettingRoundComplete()) {
      this.advanceStreetOrShowdown()
      return
    }
    this.toAct = this.nextOccupied(this.toAct, p => this.canAct(p) && (p.bet < this.currentBet || !this.acted.has(p.id)))
    this.broadcast()
    this.scheduleBot()
  }

  bettingRoundComplete() {
    return !this.seatedPlayers().some(p => this.canAct(p) && (p.bet < this.currentBet || !this.acted.has(p.id)))
  }

  collectStreetBets() {
    this.seatedPlayers().forEach(p => {
      p.bet = 0
      if (!p.folded) p.lastAction = ''
    })
    this.currentBet = 0
    this.minRaise = BIG_BLIND
    this.acted = new Set()
  }

  advanceStreetOrShowdown() {
    const contenders = this.livePlayers()
    if (contenders.length <= 1) {
      this.finishByFold()
      return
    }
    const actorsLeft = contenders.filter(p => !p.allIn)
    this.collectStreetBets()

    if (this.street === 'preflop') {
      this.board.push(this.deck.pop(), this.deck.pop(), this.deck.pop())
      this.street = 'flop'
      this.addLog('翻牌')
    } else if (this.street === 'flop') {
      this.board.push(this.deck.pop())
      this.street = 'turn'
      this.addLog('转牌')
    } else if (this.street === 'turn') {
      this.board.push(this.deck.pop())
      this.street = 'river'
      this.addLog('河牌')
    } else if (this.street === 'river') {
      this.showdown()
      return
    }

    if (actorsLeft.length <= 1) {
      this.toAct = null
      this.broadcast()
      this.later(() => this.advanceStreetOrShowdown(), 800)
      return
    }

    this.toAct = this.nextOccupied(this.button, p => this.canAct(p))
    this.broadcast()
    this.scheduleBot()
  }

  finishByFold() {
    const winner = this.livePlayers()[0]
    if (winner) {
      winner.chips += this.pot
      this.result = {
        winners: [{id: winner.id, name: winner.name, amount: this.pot, handName: ''}],
        board: this.board.slice(),
      }
      this.addLog(`${winner.name} 赢得底池 ${this.pot}`)
      winner.lastAction = '获胜'
    }
    this.seatedPlayers().forEach(p => { p.bet = 0 })
    this.toAct = null
    this.street = 'finished'
    this.broadcast()
    this.later(() => this.resetToWaiting(), NEXT_HAND_MS)
  }

  buildSidePots() {
    const contribs = this.seatedPlayers()
      .filter(p => p.contrib > 0)
      .map(p => ({id: p.id, contrib: p.contrib, folded: p.folded}))
    const levels = [...new Set(contribs.map(c => c.contrib))].sort((a, b) => a - b)
    const pots = []
    let prev = 0
    for (const level of levels) {
      const involved = contribs.filter(c => c.contrib >= level)
      const amount = (level - prev) * involved.length
      const eligible = involved.filter(c => !c.folded).map(c => c.id)
      if (amount > 0) pots.push({amount, eligible})
      prev = level
    }
    return pots
  }

  showdown() {
    while (this.board.length < 5) this.board.push(this.deck.pop())
    const pots = this.buildSidePots()
    const winners = []
    const shown = {}
    this.livePlayers().forEach(p => {
      const value = evaluate(p.cards.concat(this.board))
      shown[p.id] = value
    })

    pots.forEach(pot => {
      const eligible = pot.eligible
        .map(id => this.seatedPlayers().find(p => p.id === id))
        .filter(p => p && !p.folded && shown[p.id])
      if (!eligible.length) return
      let best = shown[eligible[0].id].score
      eligible.forEach(p => {
        if (compareScore(shown[p.id].score, best) > 0) best = shown[p.id].score
      })
      const potWinners = eligible.filter(p => compareScore(shown[p.id].score, best) === 0)
      const share = Math.floor(pot.amount / potWinners.length)
      let remainder = pot.amount - share * potWinners.length
      potWinners.forEach(p => {
        const extra = remainder > 0 ? 1 : 0
        remainder -= extra
        p.chips += share + extra
        winners.push({
          id: p.id,
          name: p.name,
          amount: share + extra,
          handName: shown[p.id].name,
        })
      })
    })

    this.result = {
      winners,
      board: this.board.slice(),
      hands: Object.fromEntries(Object.entries(shown).map(([id, v]) => [id, v.name])),
    }
    const names = [...new Set(winners.map(w => `${w.name}（${w.handName}）`))]
    this.addLog(`${names.join('、')} 赢得本手`)
    this.seatedPlayers().forEach(p => { p.bet = 0 })
    this.toAct = null
    this.street = 'showdown'
    this.broadcast()
    this.later(() => this.resetToWaiting(), NEXT_HAND_MS)
  }

  resetToWaiting() {
    this.street = 'waiting'
    this.board = []
    this.pot = 0
    this.currentBet = 0
    this.toAct = null
    this.result = null
    this.sbSeat = null
    this.bbSeat = null
    this.seatedPlayers().forEach(p => {
      p.bet = 0
      p.contrib = 0
      p.cards = []
      p.folded = false
      p.allIn = false
      p.lastAction = ''
      if (p.isBot && p.chips < BIG_BLIND) p.chips = BUY_IN
    })
    this.seatedPlayers().filter(p => p.isBot && p.chips < BUY_IN / 2).forEach(p => {
      p.chips = BUY_IN
    })
    this.broadcast()
    this.maybeStart()
  }

  publicPlayer(player, viewerId, revealAll) {
      const showCards = revealAll || player.id === viewerId || ((this.street === 'showdown' || this.street === 'finished') && !player.folded && this.result && this.result.hands)
    return {
      id: player.id,
      name: player.name,
      chips: player.chips,
      bet: player.bet,
      folded: player.folded,
      allIn: player.allIn,
      isBot: player.isBot,
      lastAction: player.lastAction,
      seat: this.findSeat(player.id),
      cards: player.cards.length ? (showCards ? player.cards.slice() : player.cards.map(() => -1)) : [],
      handName: showCards && (this.street === 'showdown' || this.street === 'finished') && this.result && this.result.hands
        ? this.result.hands[player.id] || ''
        : '',
    }
  }

  snapshotFor(viewerId) {
    const revealAll = this.street === 'showdown'
    const me = this.seatedPlayers().find(p => p.id === viewerId)
    const toCall = me ? Math.max(0, this.currentBet - me.bet) : 0
    const myTurn = !!(me && this.toAct !== null && this.seats[this.toAct] && this.seats[this.toAct].id === viewerId)
    return {
      type: 'table_state',
      tableId: this.id,
      you: viewerId,
      street: this.street,
      board: this.board.slice(),
      pot: this.pot,
      currentBet: this.currentBet,
      minRaise: this.minRaise,
      button: this.button,
      sbSeat: this.sbSeat,
      bbSeat: this.bbSeat,
      toAct: this.toAct,
      toActId: this.toAct !== null && this.seats[this.toAct] ? this.seats[this.toAct].id : null,
      myTurn,
      toCall,
      minRaiseTo: me ? Math.min(me.bet + me.chips, this.currentBet + this.minRaise) : 0,
      maxRaiseTo: me ? me.bet + me.chips : 0,
      canCheck: myTurn && toCall === 0,
      canCall: myTurn && toCall > 0,
      result: this.result,
      log: this.log.slice(),
      smallBlind: SMALL_BLIND,
      bigBlind: BIG_BLIND,
      players: this.seatedPlayers().map(p => this.publicPlayer(p, viewerId, revealAll && !p.folded)),
    }
  }

  broadcast() {
    this.seatedPlayers().filter(p => !p.isBot).forEach(p => {
      this.onBroadcast(p.id, this.snapshotFor(p.id))
    })
  }
}

module.exports = {
  PokerTable,
  MAX_SEATS,
  BUY_IN,
  SMALL_BLIND,
  BIG_BLIND,
}
