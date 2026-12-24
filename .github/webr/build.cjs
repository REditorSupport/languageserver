/** Install a pinned source revision and test the resulting tarball in a fresh webR worker. */
const fs = require('node:fs');
const path = require('node:path');
const crypto = require('node:crypto');
const { execFileSync } = require('node:child_process');
const dependencies = require('./dependencies.json');

const [revision, library, dist, cache, output] = process.argv.slice(2);
if (!output || !/^[a-f0-9]{40}$/.test(revision)) {
    throw new Error('Expected full commit ID, languageserver.so, webR dist, cache and output directory.');
}
if (require(path.resolve(dist, '../package.json')).version !== '0.6.1') {
    throw new Error('Expected webR 0.6.1.');
}
const { WebR } = require(path.resolve(dist, 'webr.cjs'));
const maxBuffer = 64 * 1024 * 1024;

function git(...args) {
    return execFileSync('git', args, { cwd: path.resolve(__dirname, '../..'), maxBuffer });
}

function sha256(bytes) {
    return crypto.createHash('sha256').update(bytes).digest('hex');
}

async function dependency(asset) {
    const file = path.join(cache, asset.sha256);
    const cached = fs.existsSync(file);
    let bytes;
    if (cached) {
        bytes = fs.readFileSync(file);
    } else {
        const response = await fetch(asset.url, { signal: AbortSignal.timeout(120000) });
        if (!response.ok) {
            throw new Error(`Cannot download ${asset.name}: HTTP ${response.status}`);
        }
        bytes = Buffer.from(await response.arrayBuffer());
    }
    if (sha256(bytes) !== asset.sha256) {
        throw new Error('Invalid dependency checksum for ' + asset.name);
    }
    if (!cached) {
        fs.writeFileSync(file, bytes);
    }
    return bytes;
}

async function unpack(r, bytes) {
    await r.FS.writeFile('/tmp/pkg.tgz', bytes);
    await r.evalRVoid('utils::untar("/tmp/pkg.tgz", exdir = "/library", tar = "internal")');
}

async function withWorker(action) {
    const r = new WebR({ baseUrl: path.resolve(dist) + '/', interactive: false });
    try {
        await r.init();
        await r.FS.mkdir('/library');
        for (const asset of dependencies) {
            await unpack(r, await dependency(asset));
        }
        return await action(r);
    } finally {
        r.close();
    }
}

async function install(r) {
    const stamp = new Date(Number(git('show', '-s', '--format=%ct', revision).toString().trim()) * 1000);
    const timestamp = stamp.toISOString().replace('T', ' ').replace(/\.\d{3}Z$/, ' UTC');
    // Archive the tree to omit Git's global PAX header, which R skips with a warning.
    const source = git('archive', '--format=tar', '--prefix=languageserver/',
        '--mtime=' + stamp.toISOString(), revision + '^{tree}',
        'DESCRIPTION', 'NAMESPACE', 'LICENSE', 'NEWS.md', 'README.md', 'R', 'man', 'inst', 'src');
    await r.FS.mkdir('/src');
    await r.FS.writeFile('/tmp/source.tar', source);
    await r.evalRVoid('utils::untar("/tmp/source.tar", exdir="/src", tar="internal")');
    await r.FS.writeFile('/tmp/languageserver.so', fs.readFileSync(library));
    await r.FS.writeFile('/tmp/install.R', fs.readFileSync(path.join(__dirname, 'install.R')));
    await r.evalRVoid('source("/tmp/install.R", local = TRUE)', { env: { revision, timestamp } });
    return execFileSync('python3', [path.join(__dirname, 'index.py')], {
        input: await r.FS.readFile('/tmp/installed.tar'), maxBuffer,
    });
}

async function build() {
    const sourceTree = git('rev-parse', revision + ':src').toString().trim();
    const stamp = path.join(path.dirname(library), path.basename(library, '.so') + '.src-tree');
    if (fs.readFileSync(stamp, 'utf8').trim() !== sourceTree) {
        throw new Error('Recompile the side module for the requested revision’s src tree.');
    }
    fs.mkdirSync(cache, { recursive: true });
    const binary = await withWorker(install);
    await withWorker(async (r) => {
        await unpack(r, binary);
        await r.FS.writeFile('/tmp/smoke.R', fs.readFileSync(path.join(__dirname, 'smoke.R')));
        await r.evalRVoid('source("/tmp/smoke.R", local = TRUE)', { env: { revision } });
    });
    fs.mkdirSync(output, { recursive: true });
    fs.writeFileSync(path.join(output, 'languageserver.tgz'), binary);
    console.log(revision, sourceTree, binary.length, sha256(binary));
}

build().catch(error => {
    console.error(error);
    process.exitCode = 1;
});
