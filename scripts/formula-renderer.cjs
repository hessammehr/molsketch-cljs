const { mathjax } = require('@mathjax/src/js/mathjax.js');
const { TeX } = require('@mathjax/src/js/input/tex.js');
const { SVG } = require('@mathjax/src/js/output/svg.js');
const { liteAdaptor } = require('@mathjax/src/js/adaptors/liteAdaptor.js');
const { RegisterHTMLHandler } = require('@mathjax/src/js/handlers/html.js');
const { MathJaxTexFont } = require('@mathjax/mathjax-tex-font/js/svg.js');
require('@mathjax/src/js/input/tex/base/BaseConfiguration.js');
require('@mathjax/src/js/input/tex/ams/AmsConfiguration.js');

const adaptor = liteAdaptor();
RegisterHTMLHandler(adaptor);

async function renderFormula(source, size) {
  // Local macros and equation labels belong to one formula.
  const document = mathjax.document('', {
    InputJax: new TeX({
      packages: ['base', 'ams'],
      formatError(_jax, error) { throw new Error(error.message); },
    }),
    OutputJax: new SVG({ fontData: MathJaxTexFont, fontCache: 'none' }),
  });
  const em = size * 96 / 72;
  const result = await document.convertPromise(source, { display: true, em, ex: 0.45 * em });
  const svg = adaptor.tags(result, 'svg')[0];
  // MathJax's SVG coordinates use one thousand units per em.
  const [, , width, height] = adaptor.getAttribute(svg, 'viewBox').split(/\s+/).map(Number);
  adaptor.setAttribute(svg, 'width', width * size / 1000 + 'pt');
  adaptor.setAttribute(svg, 'height', height * size / 1000 + 'pt');
  adaptor.removeAttribute(svg, 'style');
  return adaptor.serializeXML(svg);
}

module.exports = renderFormula;
