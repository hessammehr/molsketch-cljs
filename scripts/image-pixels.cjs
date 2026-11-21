const { readFileSync } = require('node:fs');
const {
  ColorSpace, ImageMagick, MagickColors, MagickFormat, MagickGeometry, MagickReadSettings, initializeImageMagick,
} = require('@imagemagick/magick-wasm');

const formats = {
  'image/png': MagickFormat.Png,
  'image/jpeg': MagickFormat.Jpeg,
  'image/gif': MagickFormat.Gif,
  'image/webp': MagickFormat.WebP,
};
let ready;

module.exports = async function imagePixels(bytes, mime, width, height, encoding) {
  const format = formats[mime];
  if (!format) throw new Error('Unsupported raster image format');
  // This module is used by the headless exporter. The browser uses its own codecs.
  ready ??= initializeImageMagick(readFileSync(require.resolve('@imagemagick/magick-wasm/magick.wasm')));
  await ready;
  const settings = new MagickReadSettings({ format, frameIndex: 0, frameCount: 1 });
  return ImageMagick.read(bytes, settings, image => {
    image.autoOrient();
    image.colorSpace = ColorSpace.sRGB;
    image.depth = 8;
    // Some GIFs have a first frame smaller than the logical canvas.
    if (mime === 'image/gif' && (image.page.width !== image.width || image.page.height !== image.height)) {
      const { width: canvasWidth, height: canvasHeight, x, y } = image.page;
      if (canvasWidth > 0 && canvasHeight > 0) {
        const frame = new MagickGeometry(-x, -y, canvasWidth, canvasHeight);
        image.extent(frame, image.hasAlpha ? MagickColors.Transparent : image.backgroundColor);
      }
    }
    if (image.width !== width || image.height !== height) {
      const size = new MagickGeometry(width, height);
      size.ignoreAspectRatio = true;
      image.resize(size);
    }
    const output = encoding === 'png' ? MagickFormat.Png32 : MagickFormat.Rgba;
    if (encoding === 'png') image.strip();
    return image.write(output, data => new Uint8Array(data));
  });
};
