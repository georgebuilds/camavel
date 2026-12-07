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

    if (
      window.location.hostname === 'localhost' ||
      window.location.hostname === '127.0.0.1' ||
      window.location.protocol === 'file:'
    ) {
      return
    }
    let previousUrl = window.location.href
    router.onAfterRouteChange = () => {
      const currentUrl = window.location.href
      if (currentUrl === previousUrl) return
      const paq = (window as Window & { _paq?: unknown[][] })._paq
      if (paq) {
        paq.push(['setReferrerUrl', previousUrl])
        paq.push(['setCustomUrl', currentUrl])
        paq.push(['setDocumentTitle', document.title])
        paq.push(['trackPageView'])
        paq.push(['enableLinkTracking'])
      }
      previousUrl = currentUrl
    }
  },
}

export default theme
