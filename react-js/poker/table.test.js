const assert = require('assert')
const {PokerTable} = require('./table')

function wait(ms) {
  return new Promise(resolve => setTimeout(resolve, ms))
}

async function main() {
  const snapshots = []
  const table = new PokerTable(1, {
    practiceBots: false,
    onBroadcast: (id, state) => snapshots.push({id, state}),
  })

  table.sit({id: 'p1', name: '阿明', chips: 10000})
  table.sit({id: 'p2', name: '阿强', chips: 10000})
  table.clearTimers()
  table.street = 'waiting'
  table.startHand()

  const p1 = table.snapshotFor('p1')
  const p2 = table.snapshotFor('p2')
  assert.strictEqual(p1.street, 'preflop')
  assert.strictEqual(p1.players.find(p => p.id === 'p1').cards.length, 2)
  assert.ok(p1.players.find(p => p.id === 'p1').cards.every(c => c >= 0))
  assert.ok(p1.players.find(p => p.id === 'p2').cards.every(c => c === -1))
  assert.ok(p2.players.find(p => p.id === 'p2').cards.every(c => c >= 0))
  assert.ok(p1.pot >= 30)
  assert.ok(p1.toActId)

  const actor = p1.toActId
  const other = actor === 'p1' ? 'p2' : 'p1'
  table.act(actor, 'fold')
  assert.strictEqual(table.street, 'finished')
  assert.ok(table.result.winners[0].id === other)

  table.clearTimers()
  table.resetToWaiting()
  table.clearTimers()
  table.startHand()

  // play a full hand with checks/calls until showdown or fold-win
  let guard = 0
  while (table.street !== 'showdown' && table.street !== 'finished' && table.street !== 'waiting' && guard < 40) {
    guard++
    const seat = table.toAct
    if (seat === null) {
      await wait(20)
      continue
    }
    const player = table.seats[seat]
    const state = table.snapshotFor(player.id)
    if (state.canCheck) table.act(player.id, 'check')
    else table.act(player.id, 'call')
  }
  assert.ok(table.street === 'showdown' || table.street === 'finished' || table.result)
  assert.ok(table.board.length === 5 || (table.result && table.result.winners.length))

  table.clearTimers()
  console.log('table tests passed')
}

main().catch(err => {
  console.error(err)
  process.exit(1)
})
