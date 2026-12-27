// The browser's side of src/Ports.elm. All decisions are made in Elm.
'use strict'

const SETTINGS_KEY = 'red-tetris-v3-settings'

const { ports } = Elm.Main.init({
  node: document.getElementById('app'),
  flags: {
    settings: loadSettings(),
    hash: readHash(),
    origin: location.origin,
    window: { width: innerWidth, height: innerHeight },
    seed: Date.now() % 2 ** 31,
  },
})

// --- Server ----------------------------------------------------------------

let socket
let retryDelay = 500

function connect() {
  const scheme = location.protocol === 'https:' ? 'wss' : 'ws'
  socket = new WebSocket(`${scheme}://${location.host}/ws`)
  socket.onopen = () => { retryDelay = 500 }
  socket.onmessage = ({ data }) => ports.received.send(JSON.parse(data))
  socket.onclose = () => {
    ports.socketClosed.send(null)
    setTimeout(connect, retryDelay)
    retryDelay = Math.min(2 * retryDelay, 8000)
  }
}

ports.send.subscribe(messages => {
  if (socket.readyState !== WebSocket.OPEN) return
  for (const message of messages) socket.send(JSON.stringify(message))
})

connect()

// --- Sound -----------------------------------------------------------------

let audio

function unlockAudio() {
  audio ??= new AudioContext()
  if (audio.state === 'suspended') audio.resume()
  return audio
}

function playTone({ wave, frequency, glideTo, volume, duration }, start) {
  const oscillator = audio.createOscillator()
  oscillator.type = wave
  oscillator.frequency.setValueAtTime(frequency, start)
  if (glideTo) oscillator.frequency.exponentialRampToValueAtTime(glideTo, start + duration)

  const envelope = audio.createGain()
  envelope.gain.setValueAtTime(0.0001, start)
  envelope.gain.linearRampToValueAtTime(volume, start + 0.008)
  envelope.gain.exponentialRampToValueAtTime(0.0001, start + duration)

  oscillator.connect(envelope).connect(audio.destination)
  oscillator.start(start)
  oscillator.stop(start + duration + 0.02)
}

ports.unlockAudio.subscribe(unlockAudio)

ports.tones.subscribe(tones => {
  const now = unlockAudio().currentTime
  for (const tone of tones) playTone(tone, now + tone.delay)
})

// Timers are too coarse for music, so notes are handed to the audio clock a
// little ahead of time.
const LOOKAHEAD = 0.22
let tune = null
let heads = [] // For each voice, the next note and when it is due
let conductor

ports.music.subscribe(next => {
  if (next && !tune) {
    const start = unlockAudio().currentTime + 0.06
    heads = next.voices.map(() => ({ index: 0, due: start }))
    conductor = setInterval(scheduleNotes, 60)
  } else if (!next) {
    clearInterval(conductor)
  }
  tune = next
})

function scheduleNotes() {
  const now = audio.currentTime
  tune.voices.forEach(({ wave, volume, gate, notes }, voice) => {
    const head = heads[voice]
    while (head.due < now + LOOKAHEAD) {
      const [frequency, beats] = notes[head.index]
      const length = beats * 60 / tune.beatsPerMinute
      // Notes already in the past (the tab was asleep) are skipped.
      if (frequency > 0 && head.due >= now) {
        playTone({ wave, frequency, volume: volume * tune.volume, duration: length * gate }, head.due)
      }
      head.due += length
      head.index = (head.index + 1) % notes.length
    }
  })
}

// --- Keyboard --------------------------------------------------------------

let captured = []

ports.captureKeys.subscribe(codes => { captured = codes })

// Keys whose press was suppressed. Buttons react to the space bar being
// released, so the release has to go the same way, even if the press itself
// has put an end to the capture.
const suppressed = new Set()

function isCaptured(event) {
  const elsewhere = event.ctrlKey || event.altKey || event.metaKey
    || event.target.matches?.('input, textarea, select')
  return captured.includes('*') || (captured.includes(event.code) && !elsewhere)
}

// Capturing listeners run before Elm's, whose reaction may change `captured`.
addEventListener('keydown', event => {
  if (!isCaptured(event)) return
  event.preventDefault()
  suppressed.add(event.code)
}, { capture: true })

addEventListener('keyup', event => {
  if (suppressed.delete(event.code)) event.preventDefault()
}, { capture: true })

addEventListener('blur', () => ports.blurred.send(null))

// --- Settings, address and clipboard ---------------------------------------

function loadSettings() {
  try {
    return JSON.parse(localStorage.getItem(SETTINGS_KEY))
  } catch {
    return null
  }
}

ports.saveSettings.subscribe(settings => {
  try {
    localStorage.setItem(SETTINGS_KEY, JSON.stringify(settings))
  } catch {
    // Private browsing: settings last as long as the page.
  }
})

function readHash() {
  try {
    return decodeURIComponent(location.hash)
  } catch {
    return ''
  }
}

ports.setHash.subscribe(hash => {
  history.replaceState(null, '', hash ? `#${hash}` : location.pathname)
})

// Only the user editing the address gets here; setHash doesn't.
addEventListener('hashchange', () => location.reload())

ports.copyText.subscribe(text => {
  // The clipboard only exists on HTTPS and localhost.
  if (navigator.clipboard) navigator.clipboard.writeText(text).catch(() => prompt('Copy this link:', text))
  else prompt('Copy this link:', text)
})
