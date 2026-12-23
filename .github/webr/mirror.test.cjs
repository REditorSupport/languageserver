const assert = require('node:assert/strict');
const { execFileSync } = require('node:child_process');
const { createHash } = require('node:crypto');
const fs = require('node:fs/promises');
const os = require('node:os');
const path = require('node:path');
const { test } = require('node:test');
const { checkReleases, mirror } = require('./mirror.cjs');

function release(bytes, revision) {
    const sha256 = createHash('sha256').update(bytes).digest('hex');
    return { sourceRevision: revision.repeat(40), webR: '0.6.1', r: '4.6.0', sha256 };
}

const first = release('old', 'a');
const second = release('new', 'b');

test('the next build can add a pin but cannot drop or rewrite an older one', () => {
    checkReleases([first, second], [first]);
    assert.throws(() => checkReleases([second], [first]));
    assert.throws(() => checkReleases([{ ...first, r: '4.7.0' }, second], [first]));
    assert.throws(() => checkReleases([first, first], [first]));
    assert.throws(() => checkReleases([{ ...first, sha256: '../other' }], []));
});

test('a clean Pages rebuild restores both releases at stable URLs', async (t) => {
    const directory = await fs.mkdtemp(path.join(os.tmpdir(), 'webr-site-'));
    t.after(() => fs.rm(directory, { recursive: true, force: true }));
    const releases = [first, second];
    const files = new Map(releases.map(({ sha256 }, i) => [
        'https://github.com/REditorSupport/languageserver/releases/download/webr-' + sha256 + '/languageserver.tgz',
        ['old', 'new'][i],
    ]));
    await mirror(releases, directory, async url => new Response(files.get(url)));
    assert.equal(await fs.readFile(path.join(directory, first.sha256 + '.tgz'), 'utf8'), 'old');
    assert.equal(await fs.readFile(path.join(directory, second.sha256 + '.tgz'), 'utf8'), 'new');
    assert.deepEqual(JSON.parse(await fs.readFile(path.join(directory, 'releases.json'))), releases);
});

test('a missing or corrupt historical archive blocks deployment', async (t) => {
    const directory = await fs.mkdtemp(path.join(os.tmpdir(), 'webr-site-'));
    t.after(() => fs.rm(directory, { recursive: true, force: true }));
    const publish = response => mirror([first, second], directory, async () => response);
    await assert.rejects(publish(new Response('old', { status: 404 })), /404/);
    await assert.rejects(publish(new Response('different')), /SHA-256/);
    assert.deepEqual(await fs.readdir(directory), []);
});

test('a later docs deployment cannot drop a published archive after a skipped or failed build', () => {
    const tags = ['v0.3.23', 'webr-' + first.sha256];
    checkReleases([first, second], [], tags);
    assert.throws(() => checkReleases([second], [], tags), /published/);
});

test('a queued build can publish its pin after a newer tag exists, but cannot deploy a stale site', async (t) => {
    const cwd = await fs.mkdtemp(path.join(os.tmpdir(), 'webr-queue-'));
    t.after(() => fs.rm(cwd, { recursive: true, force: true }));
    const git = (...args) => execFileSync('git', args, { cwd });
    git('init', '-q');
    git('tag', 'webr-' + second.sha256, git('write-tree').toString().trim());

    await fs.copyFile(path.join(__dirname, 'mirror.cjs'), path.join(cwd, 'mirror.cjs'));
    await fs.writeFile(path.join(cwd, 'previous.json'), '[]');
    await fs.writeFile(path.join(cwd, 'releases.json'), JSON.stringify([first]));
    const run = (...args) => execFileSync(process.execPath, ['mirror.cjs', ...args], { cwd, stdio: 'pipe' });
    run('--check', 'previous.json');
    assert.throws(() => run('site'), /Missing published webR release/);
});
