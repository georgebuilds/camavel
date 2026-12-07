import { h } from 'vue'
import DefaultTheme from 'vitepress/theme'
import type { Theme } from 'vitepress'
import AlphaBanner from './AlphaBanner.vue'
import TinkerTerminal from './TinkerTerminal.vue'
import WorkbenchTabs from './WorkbenchTabs.vue'
import './style.css'

const theme: Theme = {
  extends: DefaultTheme,
  Layout: () =>
    h(DefaultTheme.Layout, null, {
      'layout-top': () => h(AlphaBanner),
    }),
  enhanceApp({ app, router }) {
    app.component('TinkerTerminal', TinkerTerminal)
    app.component('WorkbenchTabs', WorkbenchTabs)

    if (typeof window === 'undefined') return

    router.onBeforeRouteChange = (to: string) => {
      if (/(?:^|\/camavel)\/api(?:\/|$)/.test(to)) {
        window.location.assign(to)
        return false
      }
    }
  },
}

export default theme
