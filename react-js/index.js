import React, {useCallback, useEffect, useMemo, useState} from 'react'
import {createRoot} from 'react-dom/client'

const STREET_LABEL = {
  waiting: '等待开局',
  preflop: '翻牌前',
  flop: '翻牌',
  turn: '转牌',
  river: '河牌',
  showdown: '摊牌',
  finished: '本手结束',
}

const SEAT_POS_6 = [
  {left: '50%', top: '81%'},
  {left: '13%', top: '68%'},
  {left: '13%', top: '24%'},
  {left: '50%', top: '12%'},
  {left: '87%', top: '24%'},
  {left: '87%', top: '68%'},
]

function wsUrl(token) {
  const proto = location.protocol === 'https:' ? 'wss' : 'ws'
  return `${proto}://${location.host}/ws/${token}`
}

async function postLogin(payload) {
  const res = await fetch('/login', {
    method: 'POST',
    headers: {'Content-Type': 'application/json'},
    body: JSON.stringify(payload),
  })
  const data = await res.json()
  if (!res.ok) throw new Error(data.errmsg || '登录失败')
  return data
}

function rankLabel(card) {
  const rank = card % 13
  if (rank < 8) return String(rank + 2)
  return ['10', 'J', 'Q', 'K', 'A'][rank - 8]
}

function suitLabel(card) {
  return ['♥', '♠', '♦', '♣'][Math.floor(card / 13)]
}

function isRed(card) {
  const suit = Math.floor(card / 13)
  return suit === 0 || suit === 2
}

function Card({card, small}) {
  if (card === undefined || card === null) {
    return <div className={`card empty ${small ? 'small' : ''}`} />
  }
  if (card < 0) {
    return <div className={`card back ${small ? 'small' : ''}`} />
  }
  return (
    <div className={`card ${isRed(card) ? 'red' : 'black'} ${small ? 'small' : ''}`}>
      <span className="rank">{rankLabel(card)}</span>
      <span className="suit">{suitLabel(card)}</span>
    </div>
  )
}

function Login({onAuthed}) {
  const [name, setName] = useState('')
  const [password, setPassword] = useState('')
  const [error, setError] = useState('')
  const [busy, setBusy] = useState(false)

  const submit = async (register) => {
    setBusy(true)
    setError('')
    try {
      const data = await postLogin({name, password, register})
      onAuthed(data)
    } catch (err) {
      setError(err.message)
    } finally {
      setBusy(false)
    }
  }

  return (
    <div className="login-screen">
      <form
        className="login-card"
        onSubmit={(e) => {
          e.preventDefault()
          submit(false)
        }}
      >
        <div className="brand-mark">♠</div>
        <h1>EPoker</h1>
        <p className="subtitle">德州扑克 · 坐下来就能开一局</p>
        <label className="field">
          <span>用户名</span>
          <input value={name} onChange={e => setName(e.target.value)} autoComplete="username" />
        </label>
        <label className="field">
          <span>密码</span>
          <input type="password" value={password} onChange={e => setPassword(e.target.value)} autoComplete="current-password" />
        </label>
        <div className="login-actions">
          <button className="btn" type="submit" disabled={busy}>登录</button>
          <button className="btn secondary" type="button" disabled={busy} onClick={() => submit(true)}>注册</button>
        </div>
        <p className="error-text">{error}</p>
      </form>
    </div>
  )
}

function Seat({player, displayPos, state}) {
  if (!player) return null
  const isYou = player.id === state.you
  const isActive = state.toActId === player.id
  const isButton = player.seat === state.button
  const isSb = player.seat === state.sbSeat
  const isBb = player.seat === state.bbSeat
  return (
    <div
      className={`seat ${isYou ? 'you' : ''} ${isActive ? 'active' : ''} ${player.folded ? 'folded' : ''}`}
      style={displayPos}
    >
      <div className={isYou ? 'hole-cards' : 'mini-cards'}>
        {(player.cards.length ? player.cards : [null, null]).map((card, i) => (
          <Card key={i} card={card} small={!isYou} />
        ))}
      </div>
      <div className="seat-card">
        <div className="badges">
          {isButton ? <span className="badge">D</span> : null}
          {isSb ? <span className="badge">SB</span> : null}
          {isBb ? <span className="badge">BB</span> : null}
        </div>
        <div className="seat-name">{player.name}{isYou ? '（你）' : ''}</div>
        <div className="seat-chips">{player.chips} 筹码</div>
        <div className="seat-action">{player.handName || player.lastAction || (player.allIn ? '全下' : '')}</div>
      </div>
      {player.bet > 0 ? <div className="bet-chip">{player.bet}</div> : null}
    </div>
  )
}

function Controls({state, raiseTo, setRaiseTo, onAction, error, resultText}) {
  const me = state.players.find(p => p.id === state.you)
  const myTurn = !!state.myTurn
  const minTo = state.minRaiseTo || 0
  const maxTo = state.maxRaiseTo || 0
  const canRaise = myTurn && me && maxTo > state.currentBet
  const clampedRaise = Math.min(Math.max(raiseTo || minTo, minTo), Math.max(minTo, maxTo))
  const handOver = state.street === 'showdown' || state.street === 'finished' || state.street === 'waiting'

  useEffect(() => {
    if (myTurn) setRaiseTo(minTo)
  }, [myTurn, minTo, setRaiseTo])

  if (handOver) {
    return (
      <div className="controls">
        <div className="status-banner">
          {state.street === 'waiting' ? '等待下一手开始' : (STREET_LABEL[state.street] || '本手结束')}
        </div>
        {resultText ? <div className="result-banner">{resultText}</div> : null}
        <div className="error-text">{error}</div>
      </div>
    )
  }

  return (
    <div className="controls">
      {myTurn ? (
        <div className="raise-row">
          <button className="btn secondary" disabled={!canRaise} onClick={() => setRaiseTo(minTo)}>最小</button>
          <input
            type="range"
            min={minTo}
            max={Math.max(minTo, maxTo)}
            value={clampedRaise}
            disabled={!canRaise}
            onChange={e => setRaiseTo(Number(e.target.value))}
          />
          <input
            type="number"
            value={clampedRaise}
            disabled={!canRaise}
            onChange={e => setRaiseTo(Number(e.target.value))}
          />
          <button className="btn secondary" disabled={!canRaise} onClick={() => setRaiseTo(maxTo)}>最大</button>
        </div>
      ) : null}
      <div className="control-row">
        <button className="btn danger" disabled={!myTurn} onClick={() => onAction('fold')}>弃牌</button>
        {state.canCheck || !myTurn ? (
          <button className="btn ghost" disabled={!myTurn} onClick={() => onAction('check')}>过牌</button>
        ) : (
          <button className="btn ghost" disabled={!state.canCall} onClick={() => onAction('call')}>
            跟注 {state.toCall || 0}
          </button>
        )}
        <button className="btn" disabled={!canRaise} onClick={() => onAction('raise', clampedRaise)}>加注到 {clampedRaise}</button>
        <button className="btn secondary" disabled={!myTurn} onClick={() => onAction('allin')}>全下</button>
      </div>
      <div className="error-text">{error || (myTurn ? '轮到你行动' : '等待其他玩家行动')}</div>
    </div>
  )
}

function Game({session, onLeave}) {
  const [state, setState] = useState(null)
  const [error, setError] = useState('')
  const [raiseTo, setRaiseTo] = useState(0)
  const [connected, setConnected] = useState(false)

  useEffect(() => {
    const ws = new WebSocket(wsUrl(session.token))
    ws.onopen = () => {
      setConnected(true)
      ws.send(JSON.stringify({type: 'join_table'}))
    }
    ws.onmessage = (evt) => {
      const msg = JSON.parse(evt.data)
      if (msg.type === 'table_state') {
        setState(msg)
        setError('')
      } else if (msg.type === 'error') {
        setError(msg.message)
      } else if (msg.type === 'left') {
        onLeave()
      }
    }
    ws.onclose = () => setConnected(false)
    window.__epokerSocket = ws
    return () => ws.close()
  }, [session.token, onLeave])

  const send = (payload) => {
    const ws = window.__epokerSocket
    if (ws && ws.readyState === 1) ws.send(JSON.stringify(payload))
  }

  const mySeat = state ? (state.players.find(p => p.id === state.you) || {}).seat || 0 : 0
  const seats = useMemo(() => {
    const placed = Array(6).fill(null)
    if (!state) return placed
    state.players.forEach(player => {
      const display = (player.seat - mySeat + 6) % 6
      placed[display] = player
    })
    return placed
  }, [state, mySeat])

  if (!state) {
    return (
      <div className="login-screen">
        <div className="login-card">
          <h1>EPoker</h1>
          <p className="subtitle">{connected ? '正在入座…' : '正在连接牌桌…'}</p>
        </div>
      </div>
    )
  }

  const resultText = state.result
    ? state.result.winners.map(w => `${w.name} +${w.amount}${w.handName ? ` · ${w.handName}` : ''}`).join('，')
    : ''

  return (
    <div className="table-screen">
      <header className="topbar">
        <div>
          <h1>EPoker</h1>
          <div className="meta">桌号 {state.tableId} · 盲注 {state.smallBlind}/{state.bigBlind} · {session.user.name}</div>
        </div>
        <button className="btn secondary" onClick={() => send({type: 'leave_table'})}>离开牌桌</button>
      </header>
      <div className="table-stage">
        <div className="play-column">
          <div className="table-wrap">
            <div className="poker-table" />
            <div className="table-center">
              <div className="street-badge">{STREET_LABEL[state.street] || state.street}</div>
              <div className="board">
                {[0, 1, 2, 3, 4].map(i => <Card key={i} card={state.board[i]} />)}
              </div>
            <div className="pot-badge">底池 {state.pot}</div>
            {state.street === 'waiting' ? <div className="status-banner">等待玩家入座，满两人自动开局</div> : null}
            </div>
            {seats.map((player, i) => (
              <Seat key={i} player={player} displayPos={SEAT_POS_6[i]} state={state} />
            ))}
          </div>
          <Controls
            state={state}
            raiseTo={raiseTo}
            setRaiseTo={setRaiseTo}
            error={error}
            resultText={resultText}
            onAction={(action, amount) => send({type: 'action', action, amount})}
          />
        </div>
        <aside className="side-panel">
          <h2>牌局记录</h2>
          <ul className="log-list">
            {state.log.length ? state.log.map((line, i) => <li key={i}>{line}</li>) : <li>还没有动作</li>}
          </ul>
          {resultText ? <div className="result-banner">{resultText}</div> : null}
        </aside>
      </div>
    </div>
  )
}

function App() {
  const [session, setSession] = useState(null)
  const leave = useCallback(() => setSession(null), [])
  if (!session) return <Login onAuthed={setSession} />
  return <Game session={session} onLeave={leave} />
}

createRoot(document.getElementById('app')).render(<App />)
