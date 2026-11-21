import { build } from 'esbuild';
import { copyFile } from 'node:fs/promises';
import { fileURLToPath } from 'node:url';

export async function prepareFormulas(destination) {
  await build({
    entryPoints: [fileURLToPath(new URL('formula-renderer.cjs', import.meta.url))],
    outfile: fileURLToPath(new URL('formula-renderer.js', destination)),
    platform: 'browser',
    format: 'esm',
    bundle: true,
    minify: true,
  });
  await copyFile(new URL('../node_modules/@mathjax/src/LICENSE', import.meta.url),
    new URL('MathJax-LICENSE.txt', destination));
}
