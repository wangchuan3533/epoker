const http = require('http')
const fs = require('fs')
const path = require('path')
const crypto = require('crypto')
const {WebSocketServer} = require('ws')
const {PokerTable, BUY_IN} = require('./poker/table')

const PORT = process.env.PORT || 8080
const ROOT = __dirname
const users = new Map()
const tokens = new Map()
const sockets = new Map()
const tables = new Map()

const MIME = {
  '.html': 'text/html; charset=utf-8',
  '.js': 'application/javascript; charset=utf-8',
  '.css': 'text/css; charset=utf-8',
  '.json': 'application/json; charset=utf-8',
  '.svg': 'image/svg+xml',
  '.png': 'image/png',
  '.ico': 'image/x-icon',
}

function sendJson(res, status, body) {
  const data = JSON.stringify(body)
  res.writeHead(status, {
    'Content-Type': 'application/json; charset=utf-8',
    'Content-Length': Buffer.byteLength(data),
  })
  res.end(data)
}

function readBody(req) {
  return new Promise((resolve, reject) => {
    const chunks = []
    req.on('data', c => chunks.push(c))
    req.on('end', () => {
      const raw = Buffer.concat(chunks).toString('utf8')
      if (!raw) return resolve({})
      try { resolve(JSON.parse(raw)) } catch (err) { reject(err) }
    })
    req.on('error', reject)
  })
}

function serveStatic(req, res) {
  const urlPath = decodeURIComponent((req.url || '/').split('?')[0])
  const safe = urlPath === '/' ? '/index.html' : urlPath
  const file = path.normalize(path.join(ROOT, safe))
  if (!file.startsWith(ROOT)) {
    res.writeHead(403)
    res.end('forbidden')
    return
  }
  fs.readFile(file, (err, data) => {
    if (err) {
      res.writeHead(404)
      res.end('not found')
      return
    }
    res.writeHead(200, {'Content-Type': MIME[path.extname(file)] || 'application/octet-stream'})
    res.end(data)
  })
}

function getOrCreateTable() {
  for (const table of tables.values()) {
    if (table.humanCount() < 4 && table.seats.some(s => !s)) return table
  }
  const id = tables.size + 1
  const table = new PokerTable(id, {
    onBroadcast: (playerId, state) => {
      const ws = sockets.get(playerId)
      if (ws && ws.readyState === 1) ws.send(JSON.stringify(state))
    },
    onEmpty: (tableId) => {
      tables.delete(tableId)
    },
  })
  tables.set(id, table)
  return table
}

function publicUser(user) {
  return {id: user.id, name: user.name, chips: user.chips}
}

const server = http.createServer(async (req, res) => {
  try {
    if (req.method === 'POST' && req.url === '/login') {
      const body = await readBody(req)
      const name = String(body.name || body.uid || '').trim()
      const password = String(body.password || '')
      if (!name || !password) return sendJson(res, 400, {errmsg: '请输入用户名和密码'})

      if (body.register) {
        if (users.has(name)) return sendJson(res, 409, {errmsg: '用户名已存在'})
        users.set(name, {id: name, name, password, chips: 10000})
      }

      const user = users.get(name)
      if (!user) return sendJson(res, 403, {errmsg: '用户不存在，请先注册'})
      if (user.password !== password) return sendJson(res, 403, {errmsg: '密码错误'})

      const token = crypto.randomBytes(16).toString('hex')
      tokens.set(token, user.id)
      return sendJson(res, 200, {token, user: publicUser(user)})
    }

    if (req.method === 'GET' && req.url === '/health') {
      return sendJson(res, 200, {ok: true})
    }

    serveStatic(req, res)
  } catch (err) {
    sendJson(res, 400, {errmsg: '请求无效'})
  }
})

const wss = new WebSocketServer({server, path: undefined})

wss.on('connection', (ws, req) => {
  const match = (req.url || '').match(/^\/ws\/([a-f0-9]+)/)
  const token = match && match[1]
  const userId = token && tokens.get(token)
  const user = userId && users.get(userId)
  if (!user) {
    ws.close()
    return
  }

  sockets.set(user.id, ws)
  let table = null

  const join = () => {
    if (table && table.findSeat(user.id) >= 0) return
    table = getOrCreateTable()
    table.sit(user)
  }

  ws.on('message', raw => {
    let msg
    try { msg = JSON.parse(String(raw)) } catch (err) {
      ws.send(JSON.stringify({type: 'error', message: '消息格式错误'}))
      return
    }
    try {
      if (msg.type === 'join_table') join()
      else if (msg.type === 'leave_table') {
        if (table) {
          const cash = table.leave(user.id)
          user.chips += cash
          table = null
        }
        ws.send(JSON.stringify({type: 'left', chips: user.chips}))
      } else if (msg.type === 'action') {
        if (!table) throw new Error('尚未入座')
        table.act(user.id, msg.action, msg.amount)
      } else if (msg.type === 'ping') {
        ws.send(JSON.stringify({type: 'pong'}))
      }
    } catch (err) {
      ws.send(JSON.stringify({type: 'error', message: err.message || '操作失败'}))
      if (table) table.broadcast()
    }
  })

  ws.on('close', () => {
    if (sockets.get(user.id) === ws) sockets.delete(user.id)
    if (table && table.findSeat(user.id) >= 0) {
      const cash = table.leave(user.id)
      user.chips += cash
    }
  })

  ws.send(JSON.stringify({type: 'hello', user: publicUser(user), buyIn: BUY_IN}))
})

server.listen(PORT, () => {
  console.log(`EPoker listening on http://127.0.0.1:${PORT}`)
})
