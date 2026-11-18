import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {mkdirSync, readFileSync, writeFileSync} from 'node:fs';
import {resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import initRDKit from '@rdkit/rdkit';

const repo = fileURLToPath(new URL('../', import.meta.url));
const output = resolve(process.argv[2] ?? resolve(repo, 'target/specimen'));
mkdirSync(output, {recursive: true});

const carbon = '#181919';
const leaf = '#21773F';
const vermilion = '#E54438';
const slate = '#536876';
const teal = '#3B7E88';

// Public structures from PubChem CIDs 5459840 and 6032.
const ecdysone = 'C[C@]12CC[C@H]3C(=CC(=O)[C@H]4[C@@]3(C[C@@H]([C@@H](C4)O)O)C)[C@@]1(CC[C@@H]2[C@](C)([C@@H](CCC(C)(C)O)O)O)O';
const kanamycin = 'C1[C@H]([C@@H]([C@H]([C@@H]([C@H]1N)O[C@@H]2[C@@H]([C@H]([C@@H]([C@H](O2)CN)O)O)O)O)O[C@@H]3[C@@H]([C@H]([C@@H]([C@H](O3)CO)O)N)O)N';
const lactaldehyde = 'C[C@H](O)C=O';
const lacticAcid = 'C[C@H](O)C(=O)O';
const methylLactate = 'C[C@H](O)C(=O)OC';
const benzene = 'c1ccccc1';
const azulene = 'c1ccc2cccc-2cc1';

function run(args, input) {
  const command = [resolve(repo, 'target/agent.js'), ...args];
  return JSON.parse(execFileSync(process.execPath, command, {cwd: repo, input, encoding: 'utf8'}));
}

const caption = (text, x, y, size, color = carbon, anchor = 'start', id) =>
  ({op: 'caption', id, text, pos: [x, y], style: {'font-size': size, color}, 'text-anchor': anchor});
const centred = (text, x, y, size, id, color) => caption(text, x, y, size, color, 'middle', id);
const section = (text, y) => caption(text, 8, y, 10, leaf);
const structure = (text, x, y, atoms) => ({op: 'insert', text, offset: [x, y], atoms});
const colour = color => ({op: 'style', properties: {color}});
const aromatic = () => ({op: 'aromatic', mode: 'circle'});
const rotate = (angle, x, y) => ({op: 'rotate', angle, center: [x, y]});
const atom = (id, x, y, properties) => ({op: 'add-atom', id, pos: [x, y], properties});
const bond = (a, b, order = 1) => ({op: 'add-bond', ends: [a, b], properties: {order}});
const arrow = (from, to, type, color, id, bend) =>
  ({op: 'arrow', id, from, to, 'arrow-type': type, style: {color}, bend});
const aliases = (count, first, extra) => Array.from({length: count}, (_, index) => index === 0 ? first : extra?.[index] ?? null);
const figure = (atoms, objects) => ({
  op: 'group',
  items: [...atoms.map(id => ['nodes', id]), ...objects.map(id => ['objects', id])],
});

const halfBond = 7.19921875;
const advance = Math.sqrt(3) * halfBond;
const zigzag = (x, y, length) =>
  Array.from({length}, (_, i) => [x + (i - 1) * advance, y - (i % 2 ? 0 : halfBond)]);

function drawLactaldehyde(x, y) {
  const [methyl, alpha, formyl] = zigzag(x, y, 3);
  const style = {color: vermilion};
  const colouredBond = (a, b, properties = {}) => ({
    op: 'add-bond', ends: [a, b], properties: {...properties, style},
  });
  return [
    atom('lactaldehyde', ...alpha, {style}),
    atom('lactaldehyde-methyl', ...methyl, {style}),
    atom('lactaldehyde-hydroxyl', x, y + 2 * halfBond, {elem: 'O', style}),
    atom('formyl', ...formyl, {style}),
    atom('formyl-oxygen', formyl[0], y - 3 * halfBond, {elem: 'O', style}),
    colouredBond('lactaldehyde-methyl', 'lactaldehyde'),
    colouredBond('lactaldehyde', 'formyl'),
    colouredBond('formyl', 'formyl-oxygen', {order: 2}),
    colouredBond('lactaldehyde', 'lactaldehyde-hydroxyl', {display: 'wedge'}),
  ];
}

function bocGlycine(x, y) {
  const [boc, nitrogen, alpha, acid, hydroxyl] = zigzag(x, y, 5);
  return [
    atom('boc', ...boc, {label: 'Boc'}),
    atom('amide', ...nitrogen, {elem: 'N'}),
    atom('glycine', ...alpha),
    atom('acid', ...acid),
    atom('carbonyl', acid[0], y + 2 * halfBond, {elem: 'O'}),
    atom('hydroxyl', ...hydroxyl, {elem: 'O'}),
    bond('amide', 'glycine'), bond('glycine', 'acid'),
    bond('acid', 'carbonyl', 2), bond('acid', 'hydroxyl'), bond('amide', 'boc'),
  ];
}

function acetate(id, x, y, upperDouble) {
  const methyl = `${id}-methyl`, carbonyl = `${id}-center`;
  const upper = `${id}-upper`, lower = `${id}-lower`;
  return [
    atom(methyl, x - 14.4, y), atom(carbonyl, x, y),
    atom(upper, x + 7.2, y - 12.47, {elem: 'O', charge: upperDouble ? 0 : -1}),
    atom(lower, x + 7.2, y + 12.47, {elem: 'O', charge: upperDouble ? -1 : 0}),
    bond(methyl, carbonyl), bond(carbonyl, upper, upperDouble ? 2 : 1),
    bond(carbonyl, lower, upperDouble ? 1 : 2),
  ];
}

const commands = [
  caption('Structure specimen', 8, 39, 34),
  caption('molsketch', 479, 39, 13, slate, 'end'),
  caption('Helvetica 10 pt · 14.40 pt bonds · 0.907 pt strokes', 8, 62, 10, slate),

  section('Natural products', 105),
  structure(ecdysone, 112, 181, aliases(34, 'ecdysone')), rotate(-58, 112, 181), colour(carbon),
  structure(kanamycin, 370, 179, aliases(33, 'kanamycin', {19: 'middle-hydroxyl'})),
  rotate(90, 370, 179), {op: 'reflect', axis: 'x'}, colour(carbon),
  // The neighbouring ring oxygen takes the space to the left of this hydroxyl.
  {op: 'set-atom', id: 'middle-hydroxyl', properties: {'label-alignment': 'left'}},
  centred('20-Hydroxyecdysone', 112, 249, 14, 'ecdysone-name'),
  centred('Kanamycin A', 370, 249, 14, 'kanamycin-name'),
  figure(['ecdysone'], ['ecdysone-name']),
  figure(['kanamycin'], ['kanamycin-name']),

  section('Bonds, labels and delocalisation', 293),
  ...drawLactaldehyde(42, 337),
  ...bocGlycine(160.6, 332),
  structure(benzene, 279, 337, aliases(6, 'benzene-bonds')), colour(carbon),
  structure(benzene, 341, 337, aliases(6, 'benzene-circle')), colour(teal), aromatic(),
  structure(azulene, 445, 337, aliases(10, 'azulene')), colour(leaf), aromatic(),
  centred('Lactaldehyde', 42, 382, 11, 'lactaldehyde-name'),
  centred('N-Boc-glycine', 175, 382, 11, 'boc-glycine-name'),
  centred('Benzene', 310, 382, 11, 'benzene-name'),
  centred('Azulene', 445, 382, 11, 'azulene-name'),
  centred('Alternating', 279, 397, 8, 'alternating', slate),
  centred('Delocalised', 341, 397, 8, 'delocalised', slate),
  figure(['lactaldehyde'], ['lactaldehyde-name']),
  figure(['glycine'], ['boc-glycine-name']),
  figure(['benzene-bonds', 'benzene-circle'], ['benzene-name', 'alternating', 'delocalised']),
  figure(['azulene'], ['azulene-name']),

  section('Reaction artwork', 439),
  structure(lacticAcid, 43, 489, aliases(6, 'lactic-acid')), colour(carbon),
  structure(methylLactate, 184, 489, aliases(7, 'methyl-lactate')), colour(carbon),
  arrow([84, 488], [144, 488], 'equilibrium', leaf, 'esterification'),
  centred('MeOH, H⁺', 114, 479, 9, 'conditions', leaf),
  centred('(S)-Lactic acid', 43, 535, 11, 'lactic-acid-name'),
  centred('Methyl (S)-lactate', 184, 535, 11, 'methyl-lactate-name'),
  figure(['lactic-acid', 'methyl-lactate'], ['esterification', 'conditions', 'lactic-acid-name', 'methyl-lactate-name']),
  ...acetate('left', 317, 489, true),
  ...acetate('right', 437, 489, false),
  arrow([359, 489], [403, 489], 'both', carbon, 'resonance'),
  arrow([318, 482.2], [319, 472.6], 'normal', vermilion, 'pi-electrons', [308.7, 472.8]),
  arrow([333.8, 499.9], [324.8, 494.8], 'normal', vermilion, 'lone-pair', [333.8, 491.6]),
  centred('Acetate resonance', 380, 535, 11, 'acetate-name'),
  figure(['left-center', 'right-center'], ['resonance', 'pi-electrons', 'lone-pair', 'acetate-name']),
  {op: 'select', items: []},
];

const initial = run(['--new']);
const plan = {version: 1, base: initial.revision, commands};
writeFileSync(resolve(output, 'specimen-plan.json'), JSON.stringify(plan, null, 2) + '\n');
const paths = ['molsketch', 'svg', 'smi'].flatMap(ext => ['--write', resolve(output, `specimen.${ext}`)]);
const result = run(['--new', '--plan', '-', ...paths], JSON.stringify(plan));
writeFileSync(resolve(output, 'specimen-inspection.json'), JSON.stringify(result, null, 2) + '\n');
const svgPath = resolve(output, 'specimen.svg');
const svg = readFileSync(svgPath, 'utf8');
const [left, top, right, bottom] = result.bounds;
// Add page margins to the SVG frame. Its artwork and editable payload stay intact.
const margin = 24;
const width = right - left + 2 * margin;
const height = bottom - top + 2 * margin;
writeFileSync(svgPath, svg.replace(/<svg\b[^>]*>/, tag => tag
  .replace(/\bwidth="[^"]*"/, `width="${width}pt"`)
  .replace(/\bheight="[^"]*"/, `height="${height}pt"`)
  .replace(/\bviewBox="[^"]*"/, `viewBox="${left - margin} ${top - margin} ${width} ${height}"`)));
const rdkit = await initRDKit();
const expected = rdkit.get_mol([
  ecdysone, kanamycin, lactaldehyde, 'CC(C)(C)OC(=O)NCC(=O)O',
  benzene, benzene, azulene, lacticAcid, methylLactate, 'CC(=O)[O-]', 'CC(=O)[O-]',
].join('.'));
try {
  assert.equal(readFileSync(resolve(output, 'specimen.smi'), 'utf8').trim(), expected.get_smiles(),
    'The specimen changed a connection, charge, or stereocentre.');
} finally {
  expected.delete();
}

assert.equal(result.groups.length, 8);
assert.equal(result.aromatic.length, 2);
for (const extension of ['molsketch', 'svg']) {
  const restored = run(['--input', resolve(output, `specimen.${extension}`)]);
  assert.equal(restored.revision, result.revision, `The editable ${extension} differs from the composed drawing.`);
}
console.log(`Verified ${result.nodes.length} atoms, ${result.groups.length} editable groups, and the complete drawing in ${output}`);
