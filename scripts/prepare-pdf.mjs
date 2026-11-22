import {copyFile, cp, mkdir} from 'node:fs/promises';
import {fileURLToPath} from 'node:url';

export async function preparePdf(destination) {
  const decoder = new URL(import.meta.resolve('pdf-into-svg'));
  await mkdir(destination, {recursive: true});
  await Promise.all([
    copyFile(decoder, new URL('index.js', destination)),
    cp(fileURLToPath(new URL('./runtime/', decoder)), fileURLToPath(new URL('runtime/', destination)),
      {recursive: true, filter: path => !path.endsWith('.map')}),
    copyFile(new URL('../LICENSE', decoder), new URL('pdf-into-svg-LICENSE.txt', destination)),
    copyFile(new URL('../resources/public/third-party/pdf-runtime-LICENSE.txt', import.meta.url),
      new URL('pdf-runtime-LICENSE.txt', destination)),
    copyFile(new URL('./pdf-import-worker.mjs', import.meta.url), new URL('worker.mjs', destination)),
  ]);
}
