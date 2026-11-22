import {copyFile, mkdir} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {dirname, join} from 'node:path';
import {prepareFormulas} from './prepare-formulas.mjs';
import {preparePdf} from './prepare-pdf.mjs';

const require = createRequire(import.meta.url);
const source = dirname(require.resolve('@rdkit/rdkit'));
const destination = new URL('../resources/public/vendor/', import.meta.url);
await mkdir(destination, {recursive: true});
for (const file of ['RDKit_minimal.js', 'RDKit_minimal.wasm']) {
  await copyFile(join(source, file), new URL(file, destination));
}
await copyFile(new URL('../resources/public/third-party/rdkit-LICENSE.txt', import.meta.url),
               new URL('RDKit-LICENSE.txt', destination));
for (const name of ['@xmldom/xmldom', 'react', 'react-dom', 'svgpath', 'colord']) {
  const root = dirname(require.resolve(`${name}/package.json`));
  await copyFile(join(root, name === 'colord' ? 'LICENSE.md' : 'LICENSE'),
    new URL(`${name.replaceAll('/', '-')}-LICENSE.txt`, destination));
}
await copyFile(join(dirname(require.resolve('image-size')), '..', '..', 'LICENSE'),
               new URL('image-size-LICENSE.txt', destination));
await prepareFormulas(destination);
await preparePdf(new URL('pdf/', destination));
