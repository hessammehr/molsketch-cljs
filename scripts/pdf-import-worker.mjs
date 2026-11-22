import {convertPdfToSvg} from './index.js';

// .NET 9 reserves the onmessage property for its own worker bootstrap.
self.addEventListener('message', async ({data: {bytes, options}}) => {
  try {
    self.postMessage(await convertPdfToSvg(bytes, options));
  } catch (error) {
    self.postMessage({error: error.message});
  }
}, {once: true});
