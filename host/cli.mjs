// The commands of bin/primordial.

import fs from 'node:fs/promises';
import path from 'node:path';
import { parseArgs } from 'node:util';
import { OwnCompiler, Rejected, disagreement } from './compiling.mjs';
import { compileFiles } from './files.mjs';
import { madeCompiler } from './made.mjs';
import { loadBindings, nodeHost } from './node.mjs';
import { readParts } from './parts.mjs';
import { serveProgram } from './serve.mjs';
import { startProgram } from './start.mjs';
import { startCompiler } from './thread.mjs';
import { inDirectory, runV0 } from './v0.mjs';
import { makeArtifact } from './versions.mjs';

const text = { type: 'string' };
const flag = { type: 'boolean' };
const start = { bindings: { ...text, short: 'b' }, version: text, fresh: flag, with: text };

const COMMANDS = {
  build: {
    usage: 'FILE [-o OUT] [--program] [--since OLD] [--with COMPILER]',
    does: 'Compile a program to a WebAssembly module (FILE with .wasm). With --program, it needs a main that the host can run.',
    options: { output: { ...text, short: 'o' }, program: flag, since: text, with: text },
    async run([file], { output, program, since, with: which }) {
      const { bytes } = await compile(which, { wanted: program ? 'program' : 'module', file, since });
      const target = output ?? path.join(path.dirname(file), `${path.basename(file, path.extname(file))}.wasm`);
      await fs.writeFile(target, bytes);
      console.log(`wrote ${target}`);
    },
  },
  check: {
    usage: 'FILE [--types] [--since OLD] [--with COMPILER]',
    does: 'Check a program: syntax, scope and types. With --types, print the types of its definitions.',
    options: { types: flag, since: text, with: text },
    async run([file], { types: show, since, with: which }) {
      const { types } = await compile(which, { wanted: 'types', file, since });
      for (const line of show ? types : ['ok']) console.log(line);
    },
  },
  parse: {
    usage: 'FILE [--ast]',
    does: 'Print a program back with all parentheses, or its syntax tree.',
    options: { ast: flag },
    async run([file], { ast }) {
      const { text: printed } = await compile('own', { wanted: ast ? 'tree' : 'syntax', file });
      process.stdout.write(printed.replace(/\n?$/, '\n'));
    },
  },
  run: {
    usage: 'FILE --bindings BINDINGS [--version N | --fresh] [--with COMPILER]',
    does: 'Compile a program and run it.',
    options: start,
    async run([file], options) {
      const bindings = bindingsOf(options);
      const { bytes, source } = await compile(options.with, { wanted: 'program', file });
      const host = nodeHost(bindings, {});
      try {
        await startProgram(host, await makeArtifact(bytes, source), startFrom(file, options));
      } finally {
        await host.close();
      }
    },
  },
  serve: {
    usage: 'FILE --bindings BINDINGS [--port PORT] [--listen ADDRESS] [--version N | --fresh] [--with COMPILER]',
    does: 'Compile a program and serve it, to run in a browser. The port is 8080 if there is none, and any that is free if it is 0. The address is 127.0.0.1; in a container with a published port it has to be 0.0.0.0.',
    options: { ...start, port: { ...text, short: 'p' }, listen: text },
    async run([file], options) {
      const port = whole('--port', options.port ?? '8080');
      const bindings = bindingsOf(options);
      const { bytes, source } = await compile(options.with, { wanted: 'program', file });
      await serveProgram(bytes, source, bindings, { ...startFrom(file, options), port, address: options.listen ?? '127.0.0.1' });
    },
  },
  compiler: {
    usage: '-o DIR',
    does: 'Write the compiler to a directory, with the modules that come with it.',
    files: 0,
    options: { output: { ...text, short: 'o' } },
    async run(_, { output }) {
      if (output === undefined) throw new Misused('it needs a directory: -o DIR');
      await fs.cp(await madeCompiler(), output, { recursive: true });
      console.log(`wrote ${path.join(output, 'compiler.wasm')}`);
    },
  },
};

// The command line is wrong.
class Misused extends Error {}

const usage = (name) => `primordial ${name} ${COMMANDS[name].usage}\n    ${COMMANDS[name].does}`;

const help = () => `${Object.keys(COMMANDS).map(usage).join('\n')}

BINDINGS is a JSON file that maps the names of endpoints to real resources.
OLD is the version before this one: catch-alls must not take in constructors that it didn't have.
--version starts from that version of the program and makes it the latest, and --fresh from FILE, even if the program has changed itself.
COMPILER is own, the one that is written in the language itself; v0; or both (default): use what own makes, and compare it with v0.`;

export async function main([name, ...args]) {
  if (name === undefined || ['help', '--help', '-h'].includes(name)) {
    console.log(help());
    process.exitCode = name === undefined ? 2 : 0;
    return;
  }
  try {
    const command = Object.hasOwn(COMMANDS, name) ? COMMANDS[name] : undefined;
    if (!command) throw new Misused(`there is no command '${name}'; see primordial --help`);
    const { values, positionals } = parsed(name, command, args);
    if (values.help) console.log(usage(name));
    else await command.run(positionals, values);
  } catch (e) {
    // The errors in a program say where they are, and need no more than that.
    console.error(e instanceof Rejected ? e.message : `primordial: ${e.message}`);
    process.exitCode = e instanceof Misused ? 2 : 1;
  }
}

function parsed(name, { files = 1, options }, args) {
  let result;
  try {
    result = parseArgs({ args, allowPositionals: true, options: { ...options, help: { ...flag, short: 'h' } } });
  } catch (e) {
    throw new Misused(`${e.message}\n${usage(name)}`);
  }
  if (!result.values.help && result.positionals.length !== files) throw new Misused(`it has to be: ${usage(name)}`);
  return result;
}

function bindingsOf({ bindings }) {
  if (bindings === undefined) throw new Misused('it needs --bindings BINDINGS, a JSON file');
  return loadBindings(bindings);
}

// Which version to start (versions.mjs).
const startFrom = (file, { version, fresh = false }) => ({
  version: version === undefined ? null : whole('--version', version), fresh, name: path.basename(file),
});

function whole(option, value) {
  if (!/^\d+$/.test(value)) throw new Misused(`${option} has to be a number, not '${value}'`);
  return Number(value);
}

// Compiling: { bytes, source }, { types } or { text }, as compileFiles gives them. What the compiler in the language itself says counts;
// v0 is only there to notice mistakes.
async function compile(which = 'both', task) {
  const own = async () => {
    const compiler = new OwnCompiler(startCompiler, async () => readParts(await madeCompiler()));
    try {
      return await compileFiles(compiler, task);
    } finally {
      await compiler.close();
    }
  };
  const result = async (act) => act().then((made) => ({ made }), (error) => ({ error }));
  if (!['both', 'own', 'v0'].includes(which)) throw new Misused("--with has to be 'both', 'own' or 'v0'");
  if (which === 'v0') return byV0(task);
  if (which === 'own') return own();
  const [counts, other] = await Promise.all([result(own), result(() => byV0(task))]);
  if (other.error && !(other.error instanceof Rejected)) {
    console.error(`not compared with v0: ${other.error.message}`);
  } else {
    const compared = ({ made, error }) => ({ error, types: made?.types, bytes: made && (made.bytes ?? Buffer.from(made.types.join('\n'))) });
    const what = disagreement(compared(counts), compared(other));
    if (what) console.error(`the two compilers disagree about this program: ${what}. The one in the language counts. This is a mistake in primordial.`);
  }
  if (counts.error) throw counts.error;
  return counts.made;
}

const byV0 = ({ wanted, file, since }) => inDirectory(async (dir) => {
  const old = since === undefined ? [] : ['--since', since];
  if (wanted === 'types') {
    return { types: (await runV0(null, ['check', '--types', file, ...old], {})).split('\n').filter((line) => line !== '') };
  }
  const [out, source] = [path.join(dir, 'out.wasm'), path.join(dir, 'out.prim')];
  await runV0(null, ['build', file, '-o', out, '--source', source, ...(wanted === 'program' ? ['--program'] : []), ...old], {});
  return { bytes: await fs.readFile(out), source: await fs.readFile(source, 'utf8') };
});
