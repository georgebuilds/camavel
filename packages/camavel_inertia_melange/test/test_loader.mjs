// MIT License. Synchronous Node 22 ESM mock hooks for camavel_inertia_melange unit tests.
import { registerHooks } from "node:module";

const mockState = {
  page: {
    component: "Posts/Index",
    url: "/posts",
    version: "v1",
    props: { errors: {} },
    flash: {},
  },
  visits: [],
  reloads: [],
  hookCursor: 0,
  hooks: [],
  mountedApp: null,
};

globalThis.__camavelMock = mockState;

const REACT_SOURCE = `
const state = globalThis.__camavelMock;
export function createElement(type, props, ...children) {
  const flatProps = Object.assign({}, props || {});
  if (children.length === 1) {
    flatProps.children = children[0];
  } else if (children.length > 1) {
    flatProps.children = children;
  }
  return { $$typeof: "camavel.mock.element", type, props: flatProps };
}
export function cloneElement(el, extraProps) {
  return {
    $$typeof: "camavel.mock.element",
    type: el.type,
    props: Object.assign({}, el.props || {}, extraProps || {}),
  };
}
export function useState(init) {
  const idx = state.hookCursor++;
  if (!(idx in state.hooks)) {
    state.hooks[idx] = typeof init === "function" ? init() : init;
  }
  const setState = (updater) => {
    const prev = state.hooks[idx];
    state.hooks[idx] = typeof updater === "function" ? updater(prev) : updater;
  };
  return [state.hooks[idx], setState];
}
export function useRef(init) {
  const idx = state.hookCursor++;
  if (!(idx in state.hooks)) {
    state.hooks[idx] = { current: init };
  }
  return state.hooks[idx];
}
export function useEffect(fn) { fn(); }
export function useCallback(fn) { return fn; }
export const Fragment = "React.Fragment";
export default { createElement, cloneElement, useState, useRef, useEffect, useCallback, Fragment };
`;

const REACT_DOM_SOURCE = `
export default {};
`;

const REACT_DOM_CLIENT_SOURCE = `
export function createRoot(el) {
  return {
    render(node) {
      globalThis.__camavelMock.mountedApp = { el, node };
    },
  };
}
export default { createRoot };
`;

const INERTIA_REACT_SOURCE = `
export function usePage() {
  return globalThis.__camavelMock.page;
}
export const router = {
  visit(url, options) {
    globalThis.__camavelMock.visits.push({ url, options });
  },
  reload(options) {
    globalThis.__camavelMock.reloads.push(options);
  },
};
export function Head(props) {
  return { $$typeof: "camavel.mock.element", type: "InertiaHead", props };
}
export function Link(props) {
  return { $$typeof: "camavel.mock.element", type: "InertiaLink", props };
}
export function Deferred(props) {
  return { $$typeof: "camavel.mock.element", type: "InertiaDeferred", props };
}
export function createInertiaApp(cfg) {
  globalThis.__camavelMock.createInertiaAppConfig = cfg;
}
export default { usePage, router, Head, Link, Deferred, createInertiaApp };
`;

const VIRTUAL_MODULES = new Map([
  ["react", { url: "camavel-mock:///react.mjs", source: REACT_SOURCE }],
  ["react/jsx-runtime", { url: "camavel-mock:///react-jsx.mjs", source: REACT_SOURCE }],
  ["react-dom", { url: "camavel-mock:///react-dom.mjs", source: REACT_DOM_SOURCE }],
  ["react-dom/client", { url: "camavel-mock:///react-dom-client.mjs", source: REACT_DOM_CLIENT_SOURCE }],
  ["@inertiajs/react", { url: "camavel-mock:///inertia-react.mjs", source: INERTIA_REACT_SOURCE }],
]);

const BY_URL = new Map(
  Array.from(VIRTUAL_MODULES.values()).map((entry) => [entry.url, entry.source]),
);

registerHooks({
  resolve(specifier, context, nextResolve) {
    const virtual = VIRTUAL_MODULES.get(specifier);
    if (virtual) {
      return { url: virtual.url, shortCircuit: true };
    }
    return nextResolve(specifier, context);
  },
  load(url, context, nextLoad) {
    if (BY_URL.has(url)) {
      return { format: "module", source: BY_URL.get(url), shortCircuit: true };
    }
    return nextLoad(url, context);
  },
});
