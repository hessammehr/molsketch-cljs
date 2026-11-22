module.exports = async (bytes, options) => {
  const {convertPdfToSvg} = await import('pdf-into-svg');
  return convertPdfToSvg(bytes, options);
};
