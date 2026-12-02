import { useCallback, useEffect, useRef, useState } from 'react'
import {
  Activity,
  Bot,
  Cpu,
  FlipHorizontal2,
  LoaderCircle,
  RotateCcw,
  RotateCw,
  Users,
  Wifi,
  WifiOff,
  X,
} from 'lucide-react'
import './App.css'

const API_URL = import.meta.env.VITE_API_URL || ''

const PIECES = {
  K: ['♔', 'White king'],
  Q: ['♕', 'White queen'],
  R: ['♖', 'White rook'],
  B: ['♗', 'White bishop'],
  N: ['♘', 'White knight'],
  P: ['♙', 'White pawn'],
  k: ['♚', 'Black king'],
  q: ['♛', 'Black queen'],
  r: ['♜', 'Black rook'],
  b: ['♝', 'Black bishop'],
  n: ['♞', 'Black knight'],
  p: ['♟', 'Black pawn'],
}

const PROMOTION_PIECES = {
  q: ['♕', '♛', 'Queen'],
  r: ['♖', '♜', 'Rook'],
  b: ['♗', '♝', 'Bishop'],
  n: ['♘', '♞', 'Knight'],
}

async function request(path, options = {}) {
  let response
  try {
    response = await fetch(`${API_URL}${path}`, {
      ...options,
      headers: {
        ...(options.body ? { 'Content-Type': 'application/json' } : {}),
        ...options.headers,
      },
    })
  } catch {
    const error = new Error('Cannot reach the chess backend. Check that it is running.')
    error.networkError = true
    throw error
  }

  const data = await response.json()
  if (!response.ok) {
    const error = new Error(data.detail || `Request failed (${response.status})`)
    error.status = response.status
    throw error
  }
  return data
}

function parseBoard(fen) {
  const placement = fen?.split(' ')[0]
  if (!placement) return Array(64).fill(null)

  const pieces = []
  for (const row of placement.split('/')) {
    for (const cell of row) {
      if (/\d/.test(cell)) {
        for (let count = Number(cell); count > 0; count -= 1) pieces.push(null)
      } else {
        pieces.push(cell)
      }
    }
  }
  return pieces.length === 64 ? pieces : Array(64).fill(null)
}

function stateLabel(status) {
  return {
    white_wins: 'White wins by checkmate',
    black_wins: 'Black wins by checkmate',
    stalemate: 'Draw by stalemate',
    insufficient_material: 'Draw by insufficient material',
    fifty_move_rule: 'Draw by the fifty-move rule',
  }[status] || 'Game in progress'
}

function Square({
  square,
  piece,
  light,
  selected,
  lastMove,
  legalTarget,
  captureTarget,
  showRank,
  showFile,
  disabled,
  onClick,
  onDragStart,
  onDrop,
}) {
  const pieceInfo = piece ? PIECES[piece] : null
  const squareClasses = [
    'square',
    light ? 'light-square' : 'dark-square',
    selected && 'selected-square',
    lastMove && 'last-move',
  ].filter(Boolean).join(' ')

  return (
    <button
      type="button"
      className={squareClasses}
      aria-label={`${square}${pieceInfo ? `, ${pieceInfo[1]}` : ''}${legalTarget ? ', legal destination' : ''}`}
      disabled={disabled}
      onClick={() => onClick(square)}
      onDragOver={(event) => event.preventDefault()}
      onDragStart={(event) => onDragStart(event, square)}
      onDrop={(event) => onDrop(event, square)}
    >
      {showRank && <span className="rank-label">{square[1]}</span>}
      {showFile && <span className="file-label">{square[0]}</span>}
      {pieceInfo && (
        <span
          className={`piece ${piece === piece.toUpperCase() ? 'white-piece' : 'black-piece'}`}
          draggable={!disabled}
          aria-hidden="true"
        >
          {pieceInfo[0]}
        </span>
      )}
      {legalTarget && !piece && <span className="move-indicator" aria-hidden="true" />}
      {captureTarget && <span className="capture-indicator" aria-hidden="true" />}
    </button>
  )
}

function Chessboard({
  game,
  selected,
  legalMoves,
  lastMove,
  flipped,
  disabled,
  onSquareClick,
  onDragStart,
  onDrop,
}) {
  const pieces = parseBoard(game?.fen)
  const squares = []

  for (let row = 0; row < 8; row += 1) {
    for (let col = 0; col < 8; col += 1) {
      const rank = flipped ? row + 1 : 8 - row
      const fileIndex = flipped ? 7 - col : col
      const file = String.fromCharCode(97 + fileIndex)
      const square = `${file}${rank}`
      const piece = pieces[(8 - rank) * 8 + fileIndex]
      const destinations = selected
        ? legalMoves.filter((move) => move.slice(0, 2) === selected && move.slice(2, 4) === square)
        : []

      squares.push(
        <Square
          key={square}
          square={square}
          piece={piece}
          light={(rank + fileIndex) % 2 === 0}
          selected={selected === square}
          lastMove={lastMove?.slice(0, 2) === square || lastMove?.slice(2, 4) === square}
          legalTarget={destinations.length > 0}
          captureTarget={destinations.length > 0 && Boolean(piece)}
          showRank={col === 0}
          showFile={row === 7}
          disabled={disabled}
          onClick={onSquareClick}
          onDragStart={onDragStart}
          onDrop={onDrop}
        />,
      )
    }
  }

  return (
    <div className="chessboard" role="group" aria-label="Chessboard">
      {squares}
    </div>
  )
}

function GameControls({
  mode,
  setMode,
  humanColor,
  setHumanColor,
  simulations,
  setSimulations,
  model,
  busy,
  canUndo,
  onNewGame,
  onUndo,
  onFlip,
}) {
  return (
    <section className="panel">
      <h2><Activity size={19} /> Game controls</h2>

      <div className="field-group">
        <span className="field-label">Game mode</span>
        <div className="control-row">
          <button
            type="button"
            className={mode === 'ai' ? 'active-option' : 'secondary-button'}
            aria-pressed={mode === 'ai'}
            disabled={busy}
            onClick={() => setMode('ai')}
          >
            <Bot size={16} /> Human vs AI
          </button>
          <button
            type="button"
            className={mode === 'local' ? 'active-option' : 'secondary-button'}
            aria-pressed={mode === 'local'}
            disabled={busy}
            onClick={() => setMode('local')}
          >
            <Users size={16} /> Local
          </button>
        </div>
      </div>

      {mode === 'ai' && (
        <div className="field-group">
          <span className="field-label">Play as</span>
          <div className="color-options">
            {['white', 'black'].map((color) => (
              <button
                type="button"
                key={color}
                className={humanColor === color ? 'active-option' : 'secondary-button'}
                aria-pressed={humanColor === color}
                disabled={busy}
                onClick={() => setHumanColor(color)}
              >
                {color === 'white' ? '♙ White' : '♟ Black'}
              </button>
            ))}
          </div>
        </div>
      )}

      <div className="field-group">
        <label className="field-label" htmlFor="simulations">Search simulations</label>
        <select
          id="simulations"
          value={simulations}
          disabled={busy}
          onChange={(event) => setSimulations(Number(event.target.value))}
        >
          {[25, 50, 100, 200, 500].map((count) => (
            <option key={count} value={count}>{count} simulations</option>
          ))}
        </select>
      </div>

      <div className="model-label">
        <span>Active model</span>
        <strong>{model || 'Loading…'}</strong>
      </div>

      <div className="control-row">
        <button type="button" className="primary-button" disabled={busy} onClick={onNewGame}>
          <RotateCcw size={16} /> New game
        </button>
        <button type="button" className="secondary-button" disabled={busy || !canUndo} onClick={onUndo}>
          <RotateCw size={16} /> Undo
        </button>
      </div>
      <button type="button" className="secondary-button" disabled={busy} onClick={onFlip}>
        <FlipHorizontal2 size={16} /> Flip board
      </button>
    </section>
  )
}

function MoveHistory({ moves }) {
  const rows = []
  for (let index = 0; index < moves.length; index += 2) {
    rows.push({
      number: Math.floor(index / 2) + 1,
      white: moves[index],
      black: moves[index + 1],
    })
  }

  return (
    <section className="panel">
      <h2><RotateCw size={19} /> Move history</h2>
      {rows.length === 0 ? (
        <p className="muted small">Moves will appear here.</p>
      ) : (
        <div className="history-scroll">
          <table className="history-table">
            <thead><tr><th>#</th><th>White</th><th>Black</th></tr></thead>
            <tbody>
              {rows.map((row) => (
                <tr key={row.number}>
                  <td>{row.number}.</td>
                  <td>{row.white || '—'}</td>
                  <td>{row.black || '—'}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
      )}
    </section>
  )
}

function PromotionModal({ color, options, onSelect, onCancel }) {
  return (
    <div className="modal-overlay" role="presentation" onMouseDown={onCancel}>
      <section
        className="promotion-modal"
        role="dialog"
        aria-modal="true"
        aria-labelledby="promotion-title"
        onMouseDown={(event) => event.stopPropagation()}
      >
        <button type="button" className="modal-close" aria-label="Cancel promotion" onClick={onCancel}>
          <X size={18} />
        </button>
        <h2 id="promotion-title">Promote pawn</h2>
        <p className="muted">Choose a piece for your {color} pawn.</p>
        <div className="promotion-options">
          {options.map((move) => {
            const type = move[4]
              const [whiteGlyph, blackGlyph, name] = PROMOTION_PIECES[type]
            return (
              <button
                type="button"
                key={move}
                aria-label={`Promote to ${name}`}
                onClick={() => onSelect(move)}
              >
                <span className={color === 'white' ? 'white-piece' : 'black-piece'}>
                  {color === 'white' ? whiteGlyph : blackGlyph}
                </span>
                <small>{name}</small>
              </button>
            )
          })}
        </div>
      </section>
    </div>
  )
}

function App() {
  const [game, setGame] = useState(null)
  const [online, setOnline] = useState(null)
  const [loading, setLoading] = useState(true)
  const [busy, setBusy] = useState(false)
  const [error, setError] = useState('')
  const [mode, setMode] = useState('ai')
  const [humanColor, setHumanColor] = useState('white')
  const [simulations, setSimulations] = useState(25)
  const [model, setModel] = useState('')
  const [moves, setMoves] = useState([])
  const [snapshots, setSnapshots] = useState([])
  const [selected, setSelected] = useState(null)
  const [promotion, setPromotion] = useState(null)
  const [flipped, setFlipped] = useState(false)
  const [aiPaused, setAiPaused] = useState(false)
  const requestLock = useRef(false)
  const draggingSquare = useRef(null)

  useEffect(() => {
    let active = true
    const initialize = async () => {
      try {
        const [health, initialGame] = await Promise.all([
          request('/health'),
          request('/api/new-game'),
        ])
        if (!active) return
        setGame(initialGame)
        setModel(health.model)
        setOnline(true)
      } catch (requestError) {
        if (!active) return
        setError(requestError.message)
        setOnline(false)
      } finally {
        if (active) setLoading(false)
      }
    }
    initialize()
    return () => { active = false }
  }, [])

  const aiTurn = Boolean(
    game && mode === 'ai' && game.status === 'ongoing' && game.turn !== humanColor,
  )

  useEffect(() => {
    if (!aiTurn || busy || aiPaused || requestLock.current) return undefined

    const position = game
    const runSearch = async () => {
      requestLock.current = true
      setBusy(true)
      setError('')
      try {
        const result = await request('/api/ai-move', {
          method: 'POST',
          body: JSON.stringify({ fen: position.fen, simulations }),
        })
        setSnapshots((previous) => [...previous, position])
        setMoves((previous) => [...previous, result.move])
        setGame(result)
        setOnline(true)
      } catch (requestError) {
        setError(requestError.message)
        if (requestError.networkError || requestError.status === 503) setOnline(false)
        setAiPaused(true)
      } finally {
        requestLock.current = false
        setBusy(false)
      }
    }
    runSearch()
  }, [aiTurn, aiPaused, busy, game, simulations])

  const startNewGame = useCallback(async () => {
    setBusy(true)
    setError('')
    setAiPaused(false)
    setSelected(null)
    setPromotion(null)
    try {
      const nextGame = await request('/api/new-game')
      setGame(nextGame)
      setMoves([])
      setSnapshots([])
      setOnline(true)
      setFlipped(humanColor === 'black')
    } catch (requestError) {
      setError(requestError.message)
      if (requestError.networkError || requestError.status === 503) setOnline(false)
    } finally {
      setBusy(false)
    }
  }, [humanColor])

  const playMove = useCallback(async (move) => {
    if (!game || busy || aiTurn || !game.legal_moves.includes(move)) return

    setBusy(true)
    setError('')
    setSelected(null)
    setPromotion(null)
    try {
      const nextGame = await request('/api/move', {
        method: 'POST',
        body: JSON.stringify({ fen: game.fen, move }),
      })
      setSnapshots((previous) => [...previous, game])
      setMoves((previous) => [...previous, nextGame.move || move])
      setGame(nextGame)
      setOnline(true)
    } catch (requestError) {
      setError(requestError.message)
      if (requestError.networkError || requestError.status === 503) setOnline(false)
    } finally {
      setBusy(false)
    }
  }, [aiTurn, busy, game])

  const attemptMove = useCallback((from, to) => {
    if (!game) return
    const candidates = game.legal_moves.filter(
      (move) => move.slice(0, 2) === from && move.slice(2, 4) === to,
    )
    if (candidates.length === 1) {
      playMove(candidates[0])
    } else if (candidates.length > 1) {
      setPromotion(candidates)
    }
  }, [game, playMove])

  const selectSquare = useCallback((square) => {
    if (!game || busy || aiTurn) return
    if (selected) {
      const candidates = game.legal_moves.filter(
        (move) => move.slice(0, 2) === selected && move.slice(2, 4) === square,
      )
      if (candidates.length) {
        if (candidates.length === 1) playMove(candidates[0])
        else setPromotion(candidates)
        return
      }
    }

    const piece = parseBoard(game.fen)[(8 - Number(square[1])) * 8 + square.charCodeAt(0) - 97]
    const isCurrentSidePiece = piece && (
      (game.turn === 'white' && piece === piece.toUpperCase()) ||
      (game.turn === 'black' && piece === piece.toLowerCase())
    )
    const hasLegalMove = game.legal_moves.some((move) => move.slice(0, 2) === square)
    setSelected(isCurrentSidePiece && hasLegalMove ? square : null)
  }, [aiTurn, busy, game, playMove, selected])

  const handleDragStart = useCallback((event, square) => {
    const hasLegalMove = game?.legal_moves.some((move) => move.slice(0, 2) === square)
    if (!hasLegalMove || busy || aiTurn) {
      event.preventDefault()
      return
    }
    draggingSquare.current = square
    event.dataTransfer?.setData('text/plain', square)
    if (event.dataTransfer) event.dataTransfer.effectAllowed = 'move'
  }, [aiTurn, busy, game])

  const handleDrop = useCallback((event, square) => {
    event.preventDefault()
    const from = event.dataTransfer?.getData('text/plain') || draggingSquare.current
    if (from) attemptMove(from, square)
    draggingSquare.current = null
    setSelected(null)
  }, [attemptMove])

  const undoMove = useCallback(() => {
    if (!snapshots.length || busy) return
    const undoCount = mode === 'ai' && game?.turn === humanColor && snapshots.length > 1 ? 2 : 1
    const restoreIndex = snapshots.length - undoCount
    setGame(snapshots[restoreIndex])
    setSnapshots((previous) => previous.slice(0, restoreIndex))
    setMoves((previous) => previous.slice(0, -undoCount))
    setSelected(null)
    setPromotion(null)
    setError('')
    setAiPaused(false)
  }, [busy, game, humanColor, mode, snapshots])

  const changeColor = useCallback((color) => {
    setHumanColor(color)
    setFlipped(color === 'black')
    setAiPaused(false)
  }, [])

  const currentPlayer = game?.turn === 'white' ? 'White' : 'Black'
  const boardDisabled = loading || !game || busy || aiTurn || game.status !== 'ongoing'
  const gameMessage = game?.status !== 'ongoing'
    ? stateLabel(game?.status)
    : busy && aiTurn
      ? 'AI is thinking…'
      : aiPaused
        ? 'AI search paused'
        : `${currentPlayer} to move`
  const lastMove = moves[moves.length - 1]

  return (
    <div className="app-shell">
      <header className="app-header">
        <div className="brand">
          <span className="brand-mark" aria-hidden="true">♞</span>
          <div>
            <h1>AlphaZero Chess</h1>
            <p>Neural-guided chess · Haskell + PyTorch</p>
          </div>
        </div>
        <div className={`connection ${online ? 'online' : online === false ? 'offline' : 'checking'}`} role="status">
          {online ? <Wifi size={16} /> : online === false ? <WifiOff size={16} /> : <LoaderCircle size={16} className="spinner" />}
          {online ? 'Engine online' : online === false ? 'Engine offline' : 'Connecting…'}
        </div>
      </header>

      {error && (
        <div className="error-banner" role="alert">
          <span>{error}</span>
          {aiPaused && aiTurn && (
            <button type="button" className="resume-button" onClick={() => { setError(''); setAiPaused(false) }}>
              Resume AI
            </button>
          )}
          <button type="button" aria-label="Dismiss error" onClick={() => setError('')}><X size={17} /></button>
        </div>
      )}

      <main className="game-layout">
        <section className="board-section" aria-label="Chess game">
          <PlayerBar color="black" turn={game?.turn} mode={mode} humanColor={humanColor} />
          <Chessboard
            game={game}
            selected={selected}
            legalMoves={game?.legal_moves || []}
            lastMove={lastMove}
            flipped={flipped}
            disabled={boardDisabled}
            onSquareClick={selectSquare}
            onDragStart={handleDragStart}
            onDrop={handleDrop}
          />
          <PlayerBar color="white" turn={game?.turn} mode={mode} humanColor={humanColor} />
          <div className={`game-status ${busy && aiTurn ? 'thinking' : ''}`} role="status">
            {busy && aiTurn && <LoaderCircle size={17} className="spinner" />}
            <span>{loading ? 'Connecting to the chess engine…' : gameMessage}</span>
          </div>
          {game?.status === 'ongoing' && aiPaused && aiTurn && (
            <button type="button" className="primary-button resume-game" onClick={() => { setError(''); setAiPaused(false) }}>
              Resume AI
            </button>
          )}
        </section>

        <aside className="sidebar">
          <GameControls
            mode={mode}
            setMode={setMode}
            humanColor={humanColor}
            setHumanColor={changeColor}
            simulations={simulations}
            setSimulations={setSimulations}
            model={model}
            busy={busy || loading}
            canUndo={snapshots.length > 0}
            onNewGame={startNewGame}
            onUndo={undoMove}
            onFlip={() => setFlipped((value) => !value)}
          />
          <MoveHistory moves={moves} />
          <section className="panel engine-panel">
            <h2><Cpu size={19} /> Engine information</h2>
            <Metric label="Algorithm" value="Neural PUCT" />
            <Metric label="Device" value="CPU" />
            <Metric label="Search budget" value={simulations} />
            <Metric label="Legal moves" value={game?.legal_moves.length ?? '—'} />
            <Metric label="Search time" value="Not reported" />
            <p className="muted small">
              Experimental AI. Playing strength has not been verified.
            </p>
          </section>
        </aside>
      </main>

      <footer className="app-footer">Haskell · React · FastAPI · PyTorch</footer>

      {promotion && (
        <PromotionModal
          color={game.turn}
          options={promotion}
          onSelect={playMove}
          onCancel={() => setPromotion(null)}
        />
      )}
    </div>
  )
}

function PlayerBar({ color, turn, mode, humanColor }) {
  const isHuman = mode === 'local' || color === humanColor
  const isTurn = turn === color
  return (
    <div className="player">
      <div className="player-avatar" aria-hidden="true">{color === 'white' ? '♔' : '♚'}</div>
      <div className="player-info">
        <strong>{isHuman ? 'You' : 'AlphaZero AI'}</strong>
        <span className="muted small">{color === 'white' ? 'White pieces' : 'Black pieces'}</span>
      </div>
      {isTurn && <span className="turn-tag">To move</span>}
    </div>
  )
}

function Metric({ label, value }) {
  return <div className="metric"><span>{label}</span><strong>{value}</strong></div>
}

export default App
