// Validates WGSL modules with Dawn (Tint). Reads one JSON request per line on
// stdin and answers with one JSON line on stdout:
//
//   { id, code, vertex?, fragment?, compute?, attributes: [{location, format}],
//     targets: [{location, format}] }
//   -> { id, errors: [string] }
//
// Every answer is prefixed with `@fshade ` because Dawn itself may print
// diagnostics to stdout.
//
// Dawn's null backend is used, so no GPU is needed: shader modules and
// pipelines are still fully validated by the frontend.
import { create } from 'webgpu';
import readline from 'node:readline';

const reply = (value) => console.log('@fshade ' + JSON.stringify(value));

const gpu = create(['backend=null']);
const adapter = await gpu.requestAdapter();
if (!adapter) {
    reply({ fatal: 'Dawn did not return an adapter' });
    process.exit(1);
}
const device = await adapter.requestDevice();

async function scoped(action) {
    device.pushErrorScope('validation');
    await action();
    const err = await device.popErrorScope();
    // The tests are about the generated code, not about the limits of a device.
    if (err && /exceeds the maximum [a-z- ]*limit/.test(err.message)) return [];
    return err ? [err.message] : [];
}

async function validate(req) {
    const module = device.createShaderModule({ code: req.code });
    const info = await module.getCompilationInfo();
    const errors = info.messages
        .filter(m => m.type === 'error')
        .map(m => `${m.lineNum}:${m.linePos} ${m.message}`);
    if (errors.length > 0) return errors;

    if (req.compute) {
        const e = await scoped(() =>
            device.createComputePipeline({ layout: 'auto', compute: { module, entryPoint: req.compute } }));
        if (e.length > 0) return e;
    }

    if (req.vertex) {
        const attributes = (req.attributes ?? []).map((a, i) => ({ shaderLocation: a.location, offset: i * 16, format: a.format }));
        const desc = {
            layout: 'auto',
            vertex: {
                module,
                entryPoint: req.vertex,
                buffers: attributes.length > 0 ? [{ arrayStride: attributes.length * 16, attributes }] : []
            },
            primitive: { topology: 'triangle-list' },
            depthStencil: { format: 'depth32float', depthWriteEnabled: true, depthCompare: 'always' }
        };
        if (req.fragment) {
            const targets = [];
            for (const t of req.targets ?? []) {
                while (targets.length <= t.location) targets.push(null);
                targets[t.location] = { format: t.format };
            }
            desc.fragment = { module, entryPoint: req.fragment, targets };
        }
        const e = await scoped(() => device.createRenderPipeline(desc));
        if (e.length > 0) return e;
    }

    return [];
}

reply({ ready: true });

const rl = readline.createInterface({ input: process.stdin, crlfDelay: Infinity });
for await (const line of rl) {
    if (line.trim().length === 0) continue;
    let id = null;
    try {
        const req = JSON.parse(line);
        id = req.id;
        reply({ id, errors: await validate(req) });
    } catch (e) {
        reply({ id, errors: ['validator failure: ' + (e && e.message ? e.message : String(e))] });
    }
}
process.exit(0);
