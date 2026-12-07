<script setup lang="ts">
import { computed, onBeforeUnmount, onMounted, ref } from 'vue'

type TokenKind =
  | 'plain'
  | 'cmd'
  | 'arg'
  | 'muted'
  | 'kw'
  | 'mod'
  | 'fn'
  | 'str'
  | 'punct'
  | 'type'
  | 'ctor'
  | 'field'
  | 'abstr'

interface Token {
  text: string
  kind: TokenKind
}

interface AnimState {
  phase: 1 | 2 | 3
  shellChars: number
  showBanner: boolean
  showReplPrompt: boolean
  queryLinesVisible: number
  queryLineChars: number
  outputLinesVisible: number
  showFinalPrompt: boolean
  cursorAt: 'shell' | 'query' | 'exec' | 'final' | 'none'
  typing: boolean
}

interface TimelineStep {
  delayMs: number
  state: AnimState
}

const SHELL_TOKENS: Token[] = [
  { text: 'camavel', kind: 'cmd' },
  { text: ' ', kind: 'plain' },
  { text: 'tinker', kind: 'arg' },
]

const SHELL_TEXT = SHELL_TOKENS.map((t) => t.text).join('')

const BANNER_LINES = [
  'Welcome to utop version 2.18.0 (using OCaml version 5.5.2)!',
  'Type #utop_help for help about using utop.',
]

const QUERY_LINES: { indentCh: number; tokens: Token[] }[] = [
  {
    indentCh: 0,
    tokens: [
      { text: 'Dev', kind: 'mod' },
      { text: '.with_tx (', kind: 'plain' },
      { text: 'fun', kind: 'kw' },
      { text: ' tx ->', kind: 'plain' },
    ],
  },
  {
    indentCh: 2,
    tokens: [
      { text: 'Starter_app.Models.Accounts', kind: 'mod' },
      { text: '.', kind: 'punct' },
      { text: 'find_by_email_tx', kind: 'fn' },
    ],
  },
  {
    indentCh: 4,
    tokens: [
      { text: 'tx ', kind: 'plain' },
      { text: '"alice@camavel.local"', kind: 'str' },
      { text: ');;', kind: 'punct' },
    ],
  },
]

const QUERY_LINE_TEXTS = QUERY_LINES.map((line) => line.tokens.map((t) => t.text).join(''))

const OUTPUT_LINES: { indentCh: number; tokens: Token[] }[] = [
  {
    indentCh: 0,
    tokens: [
      { text: '- : ', kind: 'muted' },
      { text: 'Starter_app.Models.Accounts.user', kind: 'type' },
      { text: ' ', kind: 'plain' },
      { text: 'option', kind: 'type' },
      { text: ' =', kind: 'muted' },
    ],
  },
  {
    indentCh: 0,
    tokens: [{ text: 'Some', kind: 'ctor' }],
  },
  {
    indentCh: 1,
    tokens: [
      { text: '{', kind: 'punct' },
      { text: 'Starter_app.Models.Accounts.', kind: 'mod' },
      { text: 'id', kind: 'field' },
      { text: ' = ', kind: 'punct' },
      { text: '<abstr>', kind: 'abstr' },
      { text: ';', kind: 'punct' },
    ],
  },
  {
    indentCh: 2,
    tokens: [
      { text: 'email', kind: 'field' },
      { text: ' = ', kind: 'punct' },
      { text: '"alice@camavel.local"', kind: 'str' },
      { text: ';', kind: 'punct' },
    ],
  },
  {
    indentCh: 2,
    tokens: [
      { text: 'password_hash', kind: 'field' },
      { text: ' =', kind: 'punct' },
    ],
  },
  {
    indentCh: 3,
    tokens: [
      {
        text: '"$argon2id$v=19$m=1024,t=1,p=1$Y2FtYXZlbHNhbHQxMjM0NTY$seeded_dev_hash_alice"',
        kind: 'str',
      },
      { text: ';', kind: 'punct' },
    ],
  },
  {
    indentCh: 2,
    tokens: [
      { text: 'email_verified_at', kind: 'field' },
      { text: ' = ', kind: 'punct' },
      { text: 'Some', kind: 'ctor' },
      { text: ' ', kind: 'plain' },
      { text: '"2026-01-01T00:00:00Z"', kind: 'str' },
      { text: ';', kind: 'punct' },
    ],
  },
  {
    indentCh: 2,
    tokens: [
      { text: 'created_at', kind: 'field' },
      { text: ' = ', kind: 'punct' },
      { text: '"2026-01-01T00:00:00.000Z"', kind: 'str' },
      { text: '}', kind: 'punct' },
    ],
  },
]

const ACCESSIBLE_TRANSCRIPT = [
  `$ ${SHELL_TEXT}`,
  ...BANNER_LINES,
  '',
  `utop # ${QUERY_LINE_TEXTS[0]}`,
  `${' '.repeat(QUERY_LINES[1].indentCh)}${QUERY_LINE_TEXTS[1]}`,
  `${' '.repeat(QUERY_LINES[2].indentCh)}${QUERY_LINE_TEXTS[2]}`,
  ...OUTPUT_LINES.map(
    (line) => `${' '.repeat(line.indentCh)}${line.tokens.map((t) => t.text).join('')}`,
  ),
  '',
  'utop #',
].join('\n')

function sliceTokens(tokens: Token[], limit: number): Token[] {
  if (limit <= 0) return []
  const result: Token[] = []
  let remaining = limit
  for (const token of tokens) {
    if (remaining <= 0) break
    if (token.text.length <= remaining) {
      result.push(token)
      remaining -= token.text.length
    } else {
      result.push({ text: token.text.slice(0, remaining), kind: token.kind })
      remaining = 0
    }
  }
  return result
}

function typingDelay(ch: string, prev: string, index: number, isQuery: boolean): number {
  const base = isQuery ? 48 : 54
  const jitter = ((index * 17 + ch.charCodeAt(0) * 7) % 23) - 10
  let extra = 0
  if (ch === ' ') extra = 24
  else if (ch === '.' || ch === '(' || ch === ')' || ch === '"') extra = 12
  else if (ch === prev) extra = -10
  else if (isQuery && ch === '_') extra = 10
  return Math.max(38, Math.min(68, base + jitter + extra))
}

function buildTimeline(): TimelineStep[] {
  const steps: TimelineStep[] = []

  // Initial landing hold so the visitor's eye settles before motion begins (520ms).
  steps.push({
    delayMs: 520,
    state: {
      phase: 1,
      shellChars: 0,
      showBanner: false,
      showReplPrompt: false,
      queryLinesVisible: 0,
      queryLineChars: 0,
      outputLinesVisible: 0,
      showFinalPrompt: false,
      cursorAt: 'shell',
      typing: false,
    },
  })

  // Step 1: type `camavel tinker` with organic human cadence.
  for (let i = 1; i <= SHELL_TEXT.length; i += 1) {
    const ch = SHELL_TEXT[i - 1]
    const prev = i > 1 ? SHELL_TEXT[i - 2] : ''
    steps.push({
      delayMs: i === SHELL_TEXT.length ? 250 : typingDelay(ch, prev, i, false),
      state: {
        phase: 1,
        shellChars: i,
        showBanner: false,
        showReplPrompt: false,
        queryLinesVisible: 0,
        queryLineChars: 0,
        outputLinesVisible: 0,
        showFinalPrompt: false,
        cursorAt: 'shell',
        typing: i < SHELL_TEXT.length,
      },
    })
  }

  // REPL boot beat (340ms): print utop banner, then open `utop # ` prompt.
  steps.push({
    delayMs: 340,
    state: {
      phase: 1,
      shellChars: SHELL_TEXT.length,
      showBanner: true,
      showReplPrompt: false,
      queryLinesVisible: 0,
      queryLineChars: 0,
      outputLinesVisible: 0,
      showFinalPrompt: false,
      cursorAt: 'none',
      typing: false,
    },
  })

  // Step 2 comprehension pause (650ms) so visitors register they are inside Tinker.
  steps.push({
    delayMs: 650,
    state: {
      phase: 2,
      shellChars: SHELL_TEXT.length,
      showBanner: true,
      showReplPrompt: true,
      queryLinesVisible: 1,
      queryLineChars: 0,
      outputLinesVisible: 0,
      showFinalPrompt: false,
      cursorAt: 'query',
      typing: false,
    },
  })

  // Type the multiline OCaml query inside `Dev.with_tx`.
  let globalIdx = 0
  for (let lineIdx = 0; lineIdx < QUERY_LINE_TEXTS.length; lineIdx += 1) {
    const lineText = QUERY_LINE_TEXTS[lineIdx]
    const isLastLine = lineIdx === QUERY_LINE_TEXTS.length - 1
    for (let c = 1; c <= lineText.length; c += 1) {
      globalIdx += 1
      const ch = lineText[c - 1]
      const prev = c > 1 ? lineText[c - 2] : ''
      const isLineEnd = c === lineText.length
      const delayMs = isLineEnd
        ? isLastLine
          ? 230 // Enter beat after `;;`
          : 145 // Brief Return beat between multiline continuation lines
        : typingDelay(ch, prev, globalIdx, true)

      steps.push({
        delayMs,
        state: {
          phase: 2,
          shellChars: SHELL_TEXT.length,
          showBanner: true,
          showReplPrompt: true,
          queryLinesVisible: lineIdx + 1,
          queryLineChars: c,
          outputLinesVisible: 0,
          showFinalPrompt: false,
          cursorAt: 'query',
          typing: !isLineEnd,
        },
      })
    }
  }

  // Brief database execution beat (220ms) modeling a fast local transaction lookup.
  steps.push({
    delayMs: 220,
    state: {
      phase: 3,
      shellChars: SHELL_TEXT.length,
      showBanner: true,
      showReplPrompt: true,
      queryLinesVisible: QUERY_LINES.length,
      queryLineChars: QUERY_LINE_TEXTS[QUERY_LINE_TEXTS.length - 1].length,
      outputLinesVisible: 0,
      showFinalPrompt: false,
      cursorAt: 'exec',
      typing: false,
    },
  })

  // Step 3: fast structured record reveal (42ms per line).
  for (let outIdx = 1; outIdx <= OUTPUT_LINES.length; outIdx += 1) {
    steps.push({
      delayMs: outIdx === OUTPUT_LINES.length ? 140 : 42,
      state: {
        phase: 3,
        shellChars: SHELL_TEXT.length,
        showBanner: true,
        showReplPrompt: true,
        queryLinesVisible: QUERY_LINES.length,
        queryLineChars: QUERY_LINE_TEXTS[QUERY_LINE_TEXTS.length - 1].length,
        outputLinesVisible: outIdx,
        showFinalPrompt: false,
        cursorAt: 'none',
        typing: false,
      },
    })
  }

  // Final settled idle prompt with gentle blinking cursor.
  steps.push({
    delayMs: 0,
    state: {
      phase: 3,
      shellChars: SHELL_TEXT.length,
      showBanner: true,
      showReplPrompt: true,
      queryLinesVisible: QUERY_LINES.length,
      queryLineChars: QUERY_LINE_TEXTS[QUERY_LINE_TEXTS.length - 1].length,
      outputLinesVisible: OUTPUT_LINES.length,
      showFinalPrompt: true,
      cursorAt: 'final',
      typing: false,
    },
  })

  return steps
}

const TIMELINE = buildTimeline()
const FINAL_INDEX = TIMELINE.length - 1

const rootEl = ref<HTMLElement | null>(null)
const stepIndex = ref<number>(0)
const isPaused = ref<boolean>(false)
const isInView = ref<boolean>(false)
const reducedMotion = ref<boolean>(false)
const isHydrated = ref<boolean>(false)

let timerId: ReturnType<typeof setTimeout> | null = null
let observer: IntersectionObserver | null = null
let motionQuery: MediaQueryList | null = null

const currentState = computed<AnimState>(() => TIMELINE[stepIndex.value].state)
const isDone = computed<boolean>(() => stepIndex.value >= FINAL_INDEX)

const visibleShellTokens = computed<Token[]>(() =>
  sliceTokens(SHELL_TOKENS, currentState.value.shellChars),
)

const visibleQueryLines = computed(() => {
  const s = currentState.value
  if (s.queryLinesVisible <= 0) return []
  return QUERY_LINES.slice(0, s.queryLinesVisible).map((line, idx) => {
    const isCurrent = idx === s.queryLinesVisible - 1
    const chars = isCurrent ? s.queryLineChars : QUERY_LINE_TEXTS[idx].length
    return {
      idx,
      indentCh: line.indentCh,
      tokens: sliceTokens(line.tokens, chars),
      showCursor: s.cursorAt === 'query' && isCurrent,
    }
  })
})

const visibleOutputLines = computed(() =>
  OUTPUT_LINES.slice(0, currentState.value.outputLinesVisible),
)

const PHASE_ITEMS = [
  { id: 1 as const, label: 'Open tinker' },
  { id: 2 as const, label: 'Query user' },
  { id: 3 as const, label: 'Typed result' },
]

function clearTimer() {
  if (timerId !== null) {
    clearTimeout(timerId)
    timerId = null
  }
}

function scheduleNext(overrideDelayMs?: number) {
  clearTimer()
  if (reducedMotion.value || isPaused.value || !isInView.value || isDone.value) {
    return
  }
  const delay = overrideDelayMs ?? TIMELINE[stepIndex.value].delayMs
  timerId = setTimeout(() => {
    timerId = null
    if (reducedMotion.value || isPaused.value || !isInView.value) return
    if (stepIndex.value < FINAL_INDEX) {
      stepIndex.value += 1
      scheduleNext()
    }
  }, delay)
}

function togglePause() {
  if (reducedMotion.value || isDone.value) return
  isPaused.value = !isPaused.value
  if (isPaused.value) {
    clearTimer()
  } else {
    scheduleNext(140)
  }
}

function skipToEnd() {
  clearTimer()
  isPaused.value = false
  stepIndex.value = FINAL_INDEX
}

function replay() {
  clearTimer()
  if (reducedMotion.value) {
    stepIndex.value = FINAL_INDEX
    return
  }
  isPaused.value = false
  stepIndex.value = 0
  scheduleNext(260)
}

function handleMotionChange(event: MediaQueryListEvent) {
  reducedMotion.value = event.matches
  if (event.matches) {
    clearTimer()
    isPaused.value = false
    stepIndex.value = FINAL_INDEX
  }
}

onMounted(() => {
  isHydrated.value = true

  if (typeof window !== 'undefined' && typeof window.matchMedia === 'function') {
    motionQuery = window.matchMedia('(prefers-reduced-motion: reduce)')
    reducedMotion.value = motionQuery.matches
    if (typeof motionQuery.addEventListener === 'function') {
      motionQuery.addEventListener('change', handleMotionChange)
    }
  }

  if (reducedMotion.value) {
    stepIndex.value = FINAL_INDEX
    return
  }

  if (typeof IntersectionObserver !== 'undefined' && rootEl.value) {
    observer = new IntersectionObserver(
      (entries) => {
        const entry = entries[0]
        if (!entry) return
        const visible = entry.isIntersecting
        isInView.value = visible
        if (visible) {
          scheduleNext()
        } else {
          clearTimer()
        }
      },
      { threshold: 0.35 },
    )
    observer.observe(rootEl.value)
  } else {
    isInView.value = true
    scheduleNext()
  }
})

onBeforeUnmount(() => {
  clearTimer()
  if (observer) {
    observer.disconnect()
    observer = null
  }
  if (motionQuery && typeof motionQuery.removeEventListener === 'function') {
    motionQuery.removeEventListener('change', handleMotionChange)
    motionQuery = null
  }
})
</script>

<template>
  <section
    ref="rootEl"
    class="fw-tinker"
    :class="{ 'is-hydrated': isHydrated, 'is-reduced': reducedMotion }"
    aria-label="Camavel Tinker interactive REPL session"
    data-testid="tinker-terminal"
  >
    <header class="fw-tinker-bar">
      <div class="fw-tinker-title-group">
        <span class="fw-tinker-dots" aria-hidden="true">
          <span class="fw-tinker-dot" />
          <span class="fw-tinker-dot" />
          <span class="fw-tinker-dot" />
        </span>
        <span class="fw-tinker-title">camavel tinker</span>
      </div>

      <div class="fw-tinker-controls" role="group" aria-label="Terminal playback controls">
        <template v-if="!reducedMotion && !isDone">
          <button
            type="button"
            class="fw-tinker-btn"
            :aria-label="isPaused ? 'Resume terminal animation' : 'Pause terminal animation'"
            @click="togglePause"
          >
            {{ isPaused ? 'Play' : 'Pause' }}
          </button>
          <button
            type="button"
            class="fw-tinker-btn"
            aria-label="Skip to completed Tinker output"
            @click="skipToEnd"
          >
            Skip
          </button>
        </template>
        <button
          v-if="!reducedMotion"
          type="button"
          class="fw-tinker-btn"
          :class="{ 'fw-tinker-btn-primary': isDone }"
          aria-label="Replay Camavel Tinker session"
          @click="replay"
        >
          Replay
        </button>
      </div>
    </header>

    <div class="fw-tinker-viewport">
      <!-- Accessible complete transcript for screen readers and search indexing -->
      <pre class="fw-sr-only"><code>{{ ACCESSIBLE_TRANSCRIPT }}</code></pre>

      <div class="fw-tinker-stage" aria-hidden="true">
        <!-- Invisible sizing ghost reserves exact rendered height across viewports (0 CLS) -->
        <div class="fw-tinker-layer fw-tinker-ghost">
          <div class="fw-tinker-line"><span class="t-prompt-sh">$ </span><span v-for="(tok, idx) in SHELL_TOKENS" :key="`gs-${idx}`" :class="`t-${tok.kind}`">{{ tok.text }}</span></div>
          <div v-for="(bLine, idx) in BANNER_LINES" :key="`gb-${idx}`" class="fw-tinker-line t-muted">{{ bLine }}</div>
          <div class="fw-tinker-line fw-tinker-spacer">&nbsp;</div>
          <div v-for="(qLine, qIdx) in QUERY_LINES" :key="`gq-${qIdx}`" class="fw-tinker-line" :style="qLine.indentCh ? { paddingLeft: `${qLine.indentCh}ch` } : undefined"><span v-if="qIdx === 0" class="t-prompt-repl">utop # </span><span v-for="(tok, tIdx) in qLine.tokens" :key="`gqt-${qIdx}-${tIdx}`" :class="`t-${tok.kind}`">{{ tok.text }}</span></div>
          <div v-for="(oLine, oIdx) in OUTPUT_LINES" :key="`go-${oIdx}`" class="fw-tinker-line" :style="oLine.indentCh ? { paddingLeft: `${oLine.indentCh}ch` } : undefined"><span v-for="(tok, tIdx) in oLine.tokens" :key="`got-${oIdx}-${tIdx}`" :class="`t-${tok.kind}`">{{ tok.text }}</span></div>
          <div class="fw-tinker-line fw-tinker-spacer">&nbsp;</div>
          <div class="fw-tinker-line"><span class="t-prompt-repl">utop # </span><span class="fw-tinker-cursor fw-tinker-cursor-static" /></div>
        </div>

        <!-- Live animated transcript layer -->
        <div class="fw-tinker-layer fw-tinker-live">
          <div class="fw-tinker-line"><span class="t-prompt-sh">$ </span><span v-for="(tok, idx) in visibleShellTokens" :key="`ls-${idx}`" :class="`t-${tok.kind}`">{{ tok.text }}</span><span v-if="currentState.cursorAt === 'shell'" class="fw-tinker-cursor" :class="{ 'is-solid': currentState.typing || isPaused }" /></div>

          <template v-if="currentState.showBanner">
            <div v-for="(bLine, idx) in BANNER_LINES" :key="`lb-${idx}`" class="fw-tinker-line t-muted">{{ bLine }}</div>
            <div class="fw-tinker-line fw-tinker-spacer">&nbsp;</div>
          </template>

          <template v-if="currentState.showReplPrompt">
            <div v-for="qLine in visibleQueryLines" :key="`lq-${qLine.idx}`" class="fw-tinker-line" :style="qLine.indentCh ? { paddingLeft: `${qLine.indentCh}ch` } : undefined"><span v-if="qLine.idx === 0" class="t-prompt-repl">utop # </span><span v-for="(tok, tIdx) in qLine.tokens" :key="`lqt-${qLine.idx}-${tIdx}`" :class="`t-${tok.kind}`">{{ tok.text }}</span><span v-if="qLine.showCursor" class="fw-tinker-cursor" :class="{ 'is-solid': currentState.typing || isPaused }" /></div>
          </template>

          <div v-if="currentState.cursorAt === 'exec'" class="fw-tinker-line t-muted"><span class="fw-tinker-cursor is-solid" /></div>

          <div v-for="(oLine, oIdx) in visibleOutputLines" :key="`lo-${oIdx}`" class="fw-tinker-line" :style="oLine.indentCh ? { paddingLeft: `${oLine.indentCh}ch` } : undefined"><span v-for="(tok, tIdx) in oLine.tokens" :key="`lot-${oIdx}-${tIdx}`" :class="`t-${tok.kind}`">{{ tok.text }}</span></div>

          <template v-if="currentState.showFinalPrompt">
            <div class="fw-tinker-line fw-tinker-spacer">&nbsp;</div>
            <div class="fw-tinker-line"><span class="t-prompt-repl">utop # </span><span class="fw-tinker-cursor" :class="{ 'fw-tinker-cursor-static': reducedMotion }" /></div>
          </template>
        </div>
      </div>
    </div>

    <footer class="fw-tinker-foot">
      <ol class="fw-tinker-steps" aria-label="Tinker walkthrough steps">
        <li
          v-for="item in PHASE_ITEMS"
          :key="item.id"
          class="fw-tinker-step"
          :class="{
            'is-active': !reducedMotion && !isDone && currentState.phase === item.id,
            'is-complete': reducedMotion || isDone || currentState.phase > item.id,
          }"
        >
          <span class="fw-tinker-step-num">{{ item.id }}</span>
          <span>{{ item.label }}</span>
        </li>
      </ol>
      <span class="fw-tinker-meta">utop 2.18 · OCaml 5.5</span>
    </footer>
  </section>
</template>
