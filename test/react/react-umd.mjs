// Share the test page's React with the package's ESM import.
// A bundled host app resolves this import through its React dependency.
export default globalThis.React;
export const {
  Component, createElement, Fragment, useCallback, useEffect, useId, useLayoutEffect, useRef, useState,
} = globalThis.React;
