import {copyFile, readFile, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {dirname, join} from 'node:path';
import {prepareFormulas} from './prepare-formulas.mjs';
import {preparePdf} from './prepare-pdf.mjs';

const root = new URL('../', import.meta.url);
const destination = new URL('target/react/', root);
const require = createRequire(import.meta.url);
const rdkit = dirname(require.resolve('@rdkit/rdkit'));
const project = JSON.parse(await readFile(new URL('package.json', root), 'utf8'));

// The stock loader is UMD and includes a Node path. This entry ships alongside the browser WASM.
const loader = await readFile(join(rdkit, 'RDKit_minimal.js'), 'utf8');
const browserLoader = loader.replaceAll(/\brequire\("node:(?:fs|crypto)"\)/g,
  'nodeModuleUnavailable()');
await writeFile(new URL('RDKit_minimal.mjs', destination), [
  'function nodeModuleUnavailable() { throw new Error("The molsketch RDKit asset requires a browser."); }',
  browserLoader,
  'export default initRDKitModule;',
  '',
].join('\n'));
await writeFile(new URL('index.js', destination), `import {MolsketchEditor, importKet, renderSvg, configureToolkit, configureFormulas, configurePdfWorker, configureEmfOutlines} from './editor.js';
import initRDKitModule from './RDKit_minimal.mjs';

configureToolkit(() => initRDKitModule({
  locateFile: () => new URL('./RDKit_minimal.wasm', import.meta.url).href,
}));
configureFormulas(() => import('./formula-renderer.js').then(module => module.default));
configurePdfWorker(new URL('./pdf/worker.mjs', import.meta.url).href);
configureEmfOutlines(new URL('./emf-outlines.json', import.meta.url).href);

export {MolsketchEditor, importKet, renderSvg, configurePdfWorker};
`);
await writeFile(new URL('index.d.ts', destination), `import type {ComponentType} from 'react';

export const MolsketchEditor: ComponentType<{
  ariaLabel?: string;
  initialDocument?: string;
  onChange?: (drawing: string) => void;
  storageKey?: string;
}>;
export function importKet(source: string): string;
export function renderSvg(drawing: string): string;
export function configurePdfWorker(url: string): void;
`);
await writeFile(new URL('package.json', destination), JSON.stringify({
  name: project.name,
  version: project.version,
  private: true,
  type: 'module',
  exports: {
    '.': {types: './index.d.ts', default: './index.js'},
    './style.css': './style.css',
  },
  peerDependencies: {
    react: '^18.3.1 || ^19.0.0',
    'react-dom': '^18.3.1 || ^19.0.0',
  },
}, null, 2) + '\n');
await Promise.all([
  copyFile(join(rdkit, 'RDKit_minimal.wasm'), new URL('RDKit_minimal.wasm', destination)),
  copyFile(new URL('resources/public/third-party/rdkit-LICENSE.txt', root), new URL('RDKit-LICENSE.txt', destination)),
  copyFile(new URL('resources/public/css/style.css', root), new URL('style.css', destination)),
  copyFile(join(dirname(require.resolve('@xmldom/xmldom/package.json')), 'LICENSE'),
    new URL('xmldom-LICENSE.txt', destination)),
  copyFile(join(dirname(require.resolve('image-size')), '..', '..', 'LICENSE'),
    new URL('image-size-LICENSE.txt', destination)),
  copyFile(join(dirname(require.resolve('svgpath/package.json')), 'LICENSE'),
    new URL('svgpath-LICENSE.txt', destination)),
  copyFile(join(dirname(require.resolve('colord/package.json')), 'LICENSE.md'),
    new URL('colord-LICENSE.txt', destination)),
  copyFile(new URL('resources/public/third-party/clipper-lib-LICENSE.txt', root),
    new URL('clipper-lib-LICENSE.txt', destination)),
  copyFile(new URL('resources/public/third-party/emf-outlines.json', root),
    new URL('emf-outlines.json', destination)),
  copyFile(new URL('resources/public/third-party/liberation-fonts-LICENSE.txt', root),
    new URL('liberation-fonts-LICENSE.txt', destination)),
  copyFile(new URL('docs/react.md', root), new URL('README.md', destination)),
  prepareFormulas(destination),
  preparePdf(new URL('pdf/', destination)),
]);
