import {execFileSync} from 'node:child_process';
import {mkdirSync, writeFileSync} from 'node:fs';
import {dirname, resolve} from 'node:path';
import {fileURLToPath} from 'node:url';

const repo = resolve(dirname(fileURLToPath(import.meta.url)), '../../../..');
const output = resolve(process.argv[2] ?? 'target/agent-example');
mkdirSync(output, {recursive: true});
const cli = resolve(repo, 'target/agent.js');
const run = (args, input) => JSON.parse(execFileSync(process.execPath, [cli, ...args], {cwd: repo, input, encoding: 'utf8'}));
const initial = run(['--new']);
const plan = {version: 1, base: initial.revision, commands: [
  {op: 'add-atom', id: 'n', pos: [50, 60], properties: {label: '15NH2'}},
  {op: 'add-atom', id: 'c', pos: [64.3984375, 60]},
  {op: 'add-bond', id: 'amine-bond', ends: ['n', 'c']},
  {op: 'adjust-charge', id: 'n', delta: 1, circled: true},
  {op: 'rotate-branch', bond: 'amine-bond', fixed: 'c', angle: 30},
  {op: 'ring', at: [65, 105], alternating: true, atoms: ['aryl', null, null, null, null, null]},
  {op: 'join', from: 'c', to: 'aryl', fit: true, id: 'joined-vertex'},
  {op: 'translate', delta: [0, -45]},
  {op: 'arrow', from: [110, 60], to: [170, 60]},
  {op: 'caption', pos: [115, 45], text: 'example', style: {'font-size': 9}},
  {op: 'insert', text: 'C[C@@H](O)C(=O)O', offset: [220, 60]},
  {op: 'select', items: 'all'}
]};
writeFileSync(resolve(output, 'plan.json'), JSON.stringify(plan, null, 2));
const extensions = ['molsketch', 'svg', 'cdxml', 'cdx', 'smi'];
const args = ['--new', '--plan', '-', ...extensions.flatMap(ext => ['--write', resolve(output, `example.${ext}`)])];
const result = run(args, JSON.stringify(plan));
writeFileSync(resolve(output, 'inspection.json'), JSON.stringify(result, null, 2));
console.log(JSON.stringify({output, atoms: result.nodes.length, bonds: result.bonds.length, exports: result.exports}, null, 2));
