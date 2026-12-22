/*
 * This code is free software; you can redistribute it and/or modify it
 * under the terms of the GNU General Public License version 2 only, as
 * published by the Free Software Foundation.  The copyright holders
 * designate this particular file as subject to the "Classpath" exception
 * as provided in the LICENSE file that accompanied this code.
 *
 * This code is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
 * version 2 for more details (a copy is included in the LICENSE file that
 * accompanied this code).
 *
 * You should have received a copy of the GNU General Public License version
 * 2 along with this work; if not, write to the Free Software Foundation,
 * Inc., 51 Franklin St, Fifth Floor, Boston, MA 02110-1301 USA.
 */
// Host services are deliberately external to the Scala.js optimizer and work
// with both JavaScript and WebAssembly modules. No exported Scala methods needed.
import fs from 'node:fs';
import v8 from 'node:v8';
import inspector from 'node:inspector';
import { SourceMap } from 'node:module';
import { ProgressDeadline } from './progress-deadline.mjs';
import os from 'node:os';
import path from 'node:path';
import { spawn, spawnSync } from 'node:child_process';
import { Worker } from 'node:worker_threads';
import { fileURLToPath, pathToFileURL } from 'node:url';

const launcher = fileURLToPath(import.meta.url);
const argv = process.argv.slice(2);
if (argv[0] === '--supervise') {
  const [module, request, result, progress, timeoutNanos, ownerPid] = argv.slice(1);
  const deadline = new ProgressDeadline(timeoutNanos);
  const owner = ownerPid === undefined ? process.ppid : Number(ownerPid);
  let timedOut = false;
  const child = spawn(process.execPath, [...process.execArgv, launcher, module,
    '--benchmark-worker-v3', request], {
    detached: process.platform !== 'win32',
    stdio: ['inherit', 'inherit', 'inherit', 'pipe'],
    env: { ...process.env, SCALA_BENCHMARK_RESULT: result, SCALA_BENCHMARK_PROGRESS: progress, SCALA_BENCHMARK_LIFELINE: '3', SCALA_BENCHMARK_DIRECTORY: path.dirname(request), SCALA_BENCHMARK_GROUP: process.platform === 'win32' ? '0' : '1' }
  });
  let workerExited = false;
  let ownerLost = false;
  let treeStopped = false;
  const killTree = () => {
    if (treeStopped) return;
    treeStopped = true;
    if (process.platform === 'win32') {
      if (!workerExited) spawnSync('taskkill', ['/PID', String(child.pid), '/T', '/F'], { stdio: 'ignore', timeout: 1000 });
    } else if (child.pid) {
      try { process.kill(-child.pid, 'SIGKILL'); } catch (error) { if (error.code !== 'ESRCH') throw error; }
    }
  };
  const stopWorker = () => {
    timedOut = true;
    killTree(); if (!workerExited) child.kill('SIGKILL');
  };
  process.once('SIGINT', stopWorker);
  process.once('SIGTERM', stopWorker);
  process.once('exit', () => { killTree(); if (!workerExited) child.kill('SIGKILL'); });
  const timer = setInterval(() => {
    // spawnSync blocks the coordinator's event loop. Detect its death here;
    // the worker separately watches this supervisor through an owned pipe.
    ownerLost = process.ppid !== owner;
    try { process.kill(owner, 0); } catch (error) { ownerLost ||= error.code === 'ESRCH'; }
    if (ownerLost) { stopWorker(); return; }
    if (fs.existsSync(progress)) {
      deadline.receive(fs.readFileSync(progress, 'utf8'));
    }
    if (deadline.expired()) {
      timedOut = true;
      console.error('Scala.js benchmark fork timed out');
      killTree(); child.kill('SIGKILL');
    }
  }, 25);
  child.on('error', error => { console.error(error); clearInterval(timer); process.exitCode = 1; });
  child.on('exit', () => { workerExited = true; killTree(); });
  child.on('close', code => {
    clearInterval(timer);
    if (ownerLost && path.basename(path.dirname(request)).startsWith('microbench-'))
      fs.rmSync(path.dirname(request), { recursive: true, force: true });
    process.exitCode = timedOut ? 1 : (code ?? 1);
  });
} else {
  const [module, ...args] = argv;
  if (args[0] === '--benchmark-worker-v3' && process.env.SCALA_BENCHMARK_LIFELINE) {
    const guard = new Worker(new URL('./worker-lifeline.mjs', import.meta.url), {
      workerData: { fd: Number(process.env.SCALA_BENCHMARK_LIFELINE), group: process.env.SCALA_BENCHMARK_GROUP === '1', directory: process.env.SCALA_BENCHMARK_DIRECTORY }
    });
    guard.on('error', () => process.exit(1));
    await new Promise((resolve, reject) => {
      guard.once('message', resolve);
      guard.once('error', reject);
      guard.once('exit', () => reject(new Error('Benchmark lifeline stopped before initialization')));
    });
    guard.unref();
  }
  const metadata = { os: os.platform(), arch: process.arch, engine: 'V8', engineVersion: process.versions.v8, osRelease: os.release(),
    cpu: os.cpus()[0]?.model ?? 'unknown', nodeOptions: JSON.stringify(process.execArgv) };
  let consumed;
  let gcProfile;
  // Linked code and source maps, by URL, to name the anonymous functions Scala.js emits for methods.
  const linkedSources = new Map();
  const linkedSource = url => {
    let entry = linkedSources.get(url);
    if (entry === undefined) {
      entry = { lines: [], map: undefined };
      if (url.startsWith('file:')) {
        const file = fileURLToPath(url);
        try { entry.lines = fs.readFileSync(file, 'utf8').split('\n'); } catch { /* unnamed frames */ }
        try { entry.map = new SourceMap(JSON.parse(fs.readFileSync(file + '.map', 'utf8'))); } catch { /* no map */ }
      }
      linkedSources.set(url, entry);
    }
    return entry;
  };
  // `$c_Lpkg_Class.prototype.method__I__D = (function` is `pkg.Class.method`; minified names are not decoded.
  const decodeName = (owner, member) => {
    const name = member.replace(/__.*$/, '').replace(/\$und/g, '_');
    const type = owner?.match(/^\$[a-z]_L(.+)$/)?.[1].replace(/_/g, '.').replace(/\$und/g, '_');
    return type ? type + '.' + name : name;
  };
  const describeFrame = frame => {
    let name = frame.functionName;
    let location = frame.url ? path.basename(frame.url) + ':' + (frame.lineNumber + 1) : '';
    if (frame.url) {
      const source = linkedSource(frame.url);
      if (!name) {
        const prefix = (source.lines[frame.lineNumber] ?? '').slice(0, frame.columnNumber);
        const member = prefix.match(/(?:([\w$]+)\.prototype\.)?([\w$]+)\s*=\s*\(?\s*(?:function\s*)?$/);
        if (member && member[2].includes('__')) name = decodeName(member[1], member[2]);
        else if (member && /^\$[a-z]_L/.test(member[2])) name = decodeName(undefined, member[2].replace(/^\$[a-z]_L/, ''));
      }
      const original = source.map?.findEntry(frame.lineNumber, frame.columnNumber);
      if (original?.originalSource) location = path.basename(original.originalSource) + ':' + (original.originalLine + 1);
    }
    return (name || '(anonymous)') + (location ? ' (' + location + ')' : '');
  };
  let inspectorSession;
  let cpuProfileOffset;
  // One v8.GCProfiler per iteration, shared by -prof gc and -prof mempool; stopped by the first to finish.
  let gcTrace;
  const gcTraceStart = () => {
    if (gcTrace === undefined) {
      gcTrace = { profiler: new v8.GCProfiler(), users: 0, statistics: undefined };
      gcTrace.profiler.start();
    }
    gcTrace.users++;
  };
  const gcTraceStop = () => {
    const trace = gcTrace;
    trace.statistics ??= trace.profiler.stop().statistics;
    if (--trace.users === 0) gcTrace = undefined;
    return trace.statistics;
  };
  let forkEvents = [];
  let userOutput = [];
  const userFiles = ['user-stdout.bin', 'user-stderr.bin', 'framework.bin'];
  const workerOutputs = [];
  const releaseUserOutput = () => {
    const descriptors = userOutput; userOutput = [];
    for (const descriptor of descriptors) if (descriptor !== undefined) fs.closeSync(descriptor);
  };
  process.once('exit', () => {
    for (const descriptor of [...userOutput, ...workerOutputs])
      if (descriptor !== undefined) try { fs.closeSync(descriptor); } catch { /* process owns these handles */ }
  });
  // An asynchronous benchmark whose result never completes leaves nothing for the event loop to run.
  let workerCompleted = false;
  if (args[0] === '--benchmark-worker-v3') process.on('beforeExit', () => {
    if (workerCompleted || process.exitCode) return;
    console.error('Benchmark fork ended without a result: an @AsyncBenchmark result never completed');
    process.exitCode = 1;
  });
  let consoleWriter;
  let consoleWriterFailed = false;
  const validateOutput = file => {
    if (fs.existsSync(file) && !fs.statSync(file).isFile() && file !== '/dev/null' && file.toUpperCase() !== 'NUL')
      throw new Error('Benchmark output destination must be a regular file: ' + file);
    fs.accessSync(fs.existsSync(file) ? file : path.dirname(path.resolve(file)), fs.constants.W_OK);
  };
  globalThis.__microbenchHost = {
    arguments: args[0] === '--benchmark-worker-v3'
      ? [args[0], fs.readFileSync(args[1], 'utf8')] : args,
    metadata,
    runtimeVersion: process.version,
    gcAvailable: typeof globalThis.gc === 'function',
    requestGC() {
      if (typeof globalThis.gc !== 'function') throw new Error('Host collection is unavailable; start Node.js with --expose-gc');
      globalThis.gc();
    },
    // -prof gc: `total_allocated_bytes` on newer V8, else heap growth plus what collections freed.
    get gcProfileExact() { return 'total_allocated_bytes' in v8.getHeapStatistics(); },
    gcProfileStart() {
      const heap = v8.getHeapStatistics();
      gcProfile = { used: heap.used_heap_size, allocated: heap.total_allocated_bytes };
      gcTraceStart();
    },
    // [allocated bytes, collections, collection time in milliseconds]
    gcProfileStop() {
      const heap = v8.getHeapStatistics();
      const statistics = gcTraceStop();
      let freed = 0, cost = 0;
      for (const entry of statistics) {
        freed += entry.beforeGC.heapStatistics.usedHeapSize - entry.afterGC.heapStatistics.usedHeapSize;
        cost += entry.cost;
      }
      const allocated = gcProfile.allocated === undefined
        ? heap.used_heap_size - gcProfile.used + freed : heap.total_allocated_bytes - gcProfile.allocated;
      gcProfile = undefined;
      return [allocated, statistics.length, cost / 1000];
    },
    // -prof mempool: V8 keeps no peaks, so take the largest use before each collection and at the end.
    mempoolStart() { gcTraceStart(); },
    // { space: peak bytes }; the end of the iteration is read before the trace allocates.
    mempoolStop() {
      const peaks = {};
      const observe = (name, used) => { peaks[name] = Math.max(peaks[name] ?? 0, used); };
      for (const space of v8.getHeapSpaceStatistics()) observe(space.space_name, space.space_used_size);
      for (const entry of gcTraceStop())
        for (const space of entry.beforeGC.heapSpaceStatistics) observe(space.spaceName, space.spaceUsedSize);
      return peaks;
    },
    // -prof comp: V8 flags, such as tracing, can change while the process runs.
    v8Flags(flags) { v8.setFlagsFromString(flags); },
    // -prof stack: V8's sampling CPU profiler.
    cpuProfileStart(intervalMicros) {
      if (inspectorSession === undefined) {
        inspectorSession = new inspector.Session();
        inspectorSession.connect();
        inspectorSession.post('Profiler.enable');
      }
      inspectorSession.post('Profiler.setSamplingInterval', { interval: intervalMicros });
      const before = process.hrtime.bigint();
      let started;
      inspectorSession.post('Profiler.start', () => { started = process.hrtime.bigint(); });
      // The profile clock is V8's: the offset to hrtime is fixed, taken at the start.
      cpuProfileOffset = Number((before + (started ?? before)) / 2n / 1000n);
    },
    // Microseconds on the hrtime clock, for iteration boundaries.
    cpuProfileClock() { return Number(process.hrtime.bigint() / 1000n); },
    // Flattened [iteration, stack, samples, ...] for samples within the given [start, end) intervals of iterations.
    // Each stack is the state and up to `lines` frames, top first, one per line.
    cpuProfileStop(lines, intervals) {
      let profile;
      inspectorSession.post('Profiler.stop', (error, reply) => { if (error) throw error; profile = reply.profile; });
      const toHrtime = profile.startTime - cpuProfileOffset;
      const nodes = new Map(profile.nodes.map(node => [node.id, node]));
      const parents = new Map();
      for (const node of profile.nodes) for (const child of node.children ?? []) parents.set(child, node.id);
      // Samples are in time order: one pass over the intervals. Stacks are described once per profile node.
      const stacks = new Map();
      const stackOf = id => {
        let key = stacks.get(id);
        if (key === undefined) {
          const frames = [];
          for (let current = id; current !== undefined && frames.length < lines; current = parents.get(current)) {
            const frame = nodes.get(current).callFrame;
            if (frame.functionName === '(root)') break;
            frames.push(describeFrame(frame));
          }
          key = 'RUNNABLE\n' + frames.join('\n');
          stacks.set(id, key);
        }
        return key;
      };
      const counts = new Map();
      let time = profile.startTime;
      let interval = 0;
      for (let index = 0; index < profile.samples.length; index++) {
        time += profile.timeDeltas[index];
        const at = time - toHrtime;
        while (interval < intervals.length && at >= intervals[interval + 1]) interval += 2;
        if (interval >= intervals.length || at < intervals[interval]) continue;
        const key = interval / 2 + '\0' + stackOf(profile.samples[index]);
        counts.set(key, (counts.get(key) ?? 0) + 1);
      }
      return [...counts].flatMap(([key, count]) => {
        const split = key.indexOf('\0');
        return [Number(key.slice(0, split)), key.slice(split + 1), count];
      });
    },
    sleep(milliseconds) {
      if (milliseconds > 0) Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, milliseconds);
    },
    stringify(value) { return JSON.stringify(value); },
    parse(text) { return JSON.parse(text); },
    // An externally observable, bounded root; never accumulate all consumed data.
    consume(value) { consumed = value; },
    get consumed() { return consumed; },
    validateOutput,
    write(file, text) { validateOutput(file); fs.writeFileSync(file, text, 'utf8'); },
    consoleWrite(bytes, channel, timeoutNanos) {
      const fail = message => { const error = new Error(message); error.code = 'SCALA_BENCHMARK_OUTPUT'; throw error; };
      if (consoleWriterFailed) fail('Console output channel is unusable');
      if (!consoleWriter) {
        consoleWriter = new Worker(new URL('./console-writer.mjs', import.meta.url));
        consoleWriter.on('error', () => { consoleWriterFailed = true; });
        consoleWriter.unref();
      }
      const signal = new SharedArrayBuffer(1028);
      const state = new Int32Array(signal, 0, 1);
      consoleWriter.postMessage({ bytes, channel, signal });
      const budget = BigInt(timeoutNanos);
      const milliseconds = Number(budget > 2147483647000000n ? 2147483647n : (budget + 999999n) / 1000000n);
      const waited = Atomics.wait(state, 0, 0, Math.max(1, milliseconds));
      if (waited === 'timed-out' || Atomics.load(state, 0) !== 1) {
        consoleWriterFailed = true;
        const message = Buffer.from(signal, 4).toString('utf8').split('\0')[0];
        fail(message || 'Console output timed out');
      }
    },
    progress(message) {
      if (process.env.SCALA_BENCHMARK_PROGRESS)
        fs.writeFileSync(process.env.SCALA_BENCHMARK_PROGRESS, message);
    },
    event(sequence, text) {
      const directory = process.env.SCALA_BENCHMARK_DIRECTORY;
      if (!directory || !Number.isSafeInteger(sequence) || sequence < 0) throw new Error('Invalid worker event');
      const pending = path.join(directory, 'event.pending');
      fs.writeFileSync(pending, text, 'utf8');
      fs.renameSync(pending, path.join(directory, 'event-' + String(sequence).padStart(10, '0')));
    },
    userWrite(bytes, channel) {
      const index = channel - 1;
      if (index < 0 || index > 2) throw new Error('Invalid user output channel');
      if (!process.env.SCALA_BENCHMARK_DIRECTORY) throw new Error('Missing user output directory');
      const descriptor = workerOutputs[index] ??= fs.openSync(path.join(process.env.SCALA_BENCHMARK_DIRECTORY, userFiles[index]), 'a');
      const data = Buffer.from(bytes);
      let offset = 0;
      while (offset < data.length) offset += fs.writeSync(descriptor, data, offset, data.length - offset);
    },
    userClose(channel) {
      const index = channel - 1;
      if (index < 0 || index > 2) throw new Error('Invalid user output channel');
      const descriptor = workerOutputs[index]; workerOutputs[index] = undefined;
      if (descriptor !== undefined) fs.closeSync(descriptor);
    },
    readUserOutput(channel) {
      if (channel < 1 || channel > 3) throw new Error('Invalid user output channel');
      const descriptor = userOutput[channel - 1];
      if (descriptor === undefined) return new Int8Array(0);
      const bytes = Buffer.allocUnsafe(8192);
      const count = fs.readSync(descriptor, bytes, 0, bytes.length, null);
      return new Int8Array(bytes.buffer, bytes.byteOffset, count);
    },
    releaseUserOutput,
    takeEvents() { const result = forkEvents; forkEvents = []; return result; },
    complete(text) {
      if (!process.env.SCALA_BENCHMARK_RESULT) throw new Error('Missing worker result path');
      fs.writeFileSync(process.env.SCALA_BENCHMARK_RESULT, text, 'utf8');
      workerCompleted = true;
    },
    fork(request, timeoutNanos) {
      if (userOutput.some(descriptor => descriptor !== undefined))
        throw new Error('Previous benchmark user output was not released');
      forkEvents = [];
      const streams = JSON.parse(request).stdio === true;
      const observing = JSON.parse(request).events === true;
      const directOutput = JSON.parse(request).directOutput !== false;
      const directory = fs.mkdtempSync(path.join(os.tmpdir(), 'microbench-'));
      const requestFile = path.join(directory, 'request.json');
      const result = path.join(directory, 'result.json');
      const progress = path.join(directory, 'deadline');
      const output = path.join(directory, 'stdout.txt');
      const errors = path.join(directory, 'stderr.txt');
      try {
        fs.writeFileSync(requestFile, request, 'utf8');
        if (streams) for (const file of userFiles) fs.writeFileSync(path.join(directory, file), Buffer.alloc(0));
        // The asynchronous supervisor enforces iteration deadlines while this
        // synchronous coordinator is waiting, including for non-returning code.
        let outcome;
        let descriptor, errorDescriptor;
        try {
          descriptor = fs.openSync(output, 'w');
          errorDescriptor = fs.openSync(errors, 'w');
          outcome = spawnSync(process.execPath, [...process.execArgv, launcher, '--supervise',
            module, requestFile, result, progress, String(timeoutNanos), String(process.pid)], { stdio: ['inherit', descriptor, errorDescriptor] });
        } finally {
          if (descriptor !== undefined) fs.closeSync(descriptor);
          if (errorDescriptor !== undefined) fs.closeSync(errorDescriptor);
        }
        if (directOutput && (fs.statSync(output).size > 0 || fs.statSync(errors).size > 0)) {
          const budget = BigInt(timeoutNanos);
          const milliseconds = Number(((budget + 999999n) / 1000000n) > 2147483647n ? 2147483647n : ((budget + 999999n) / 1000000n));
          const relay = spawnSync(process.execPath, [fileURLToPath(new URL('./output-relay.mjs', import.meta.url)), output, errors], {
            stdio: ['ignore', 'inherit', 'inherit'], timeout: Math.max(1, milliseconds), killSignal: 'SIGKILL'
          });
          if (relay.error || relay.status !== 0) {
            let benchmarkFailure = '';
            if (outcome.status === 0 && fs.existsSync(result) && fs.lstatSync(result).isFile()) {
              try {
                const text = fs.readFileSync(result, 'utf8');
                if (text.trimStart().startsWith('{')) {
                  const record = JSON.parse(text);
                  if (record.failureVersion === 1) benchmarkFailure = `; ${record.benchmarkType}: ${record.message}`;
                }
              } catch { /* The runtime validates malformed records when output is healthy. */ }
            }
            const error = new Error(`Benchmark output relay failed or timed out; worker status ${outcome.status ?? outcome.signal}${benchmarkFailure}`);
            error.code = 'SCALA_BENCHMARK_OUTPUT';
            throw error;
          }
        }
        if (outcome.error) throw outcome.error;
        if (outcome.status !== 0) throw new Error(`Benchmark fork exited with ${outcome.status ?? outcome.signal}`);
        if (!fs.lstatSync(result).isFile()) throw new Error('Missing or non-regular benchmark result file');
        return JSON.stringify({ result: fs.readFileSync(result, 'utf8'),
          output: directOutput ? '' : fs.readFileSync(output, 'utf8') + fs.readFileSync(errors, 'utf8') });
      } catch (error) {
        // A captured destination is replayed by Scala, including when no result can be returned.
        if (!directOutput) error.benchmarkOutput = [output, errors]
          .filter(file => fs.existsSync(file) && fs.lstatSync(file).isFile())
          .map(file => fs.readFileSync(file, 'utf8')).join('');
        throw error;
      } finally {
        try {
          if (observing) {
            const files = fs.readdirSync(directory).filter(name => /^event-[0-9]{10}$/.test(name)).sort();
            forkEvents = files.map((name, index) => {
              const file = path.join(directory, name);
              if (name !== 'event-' + String(index).padStart(10, '0') || !fs.lstatSync(file).isFile() || fs.statSync(file).size > 64 * 1024 * 1024)
                throw new Error('Invalid fork event sequence');
              return fs.readFileSync(file, 'utf8');
            });
          }
        } finally {
          try {
            if (streams) {
              // Open before unlink: draining remains bounded and crash-safe without retaining the RPC directory.
              for (const file of userFiles) {
                const target = path.join(directory, file);
                if (!fs.lstatSync(target).isFile()) throw new Error('Invalid user output file');
                userOutput.push(fs.openSync(target, 'r'));
              }
            }
          } catch (error) { releaseUserOutput(); throw error; }
          finally { fs.rmSync(directory, { recursive: true, force: true }); }
        }
      }
    },
    exit(status) { process.exit(status); }
  };
  await import(pathToFileURL(module).href);
}
