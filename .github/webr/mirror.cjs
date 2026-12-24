// GitHub Pages replaces the whole site on each deployment. Restore every
// pinned archive from its release, including versions used by older clients.
const assert = require('node:assert/strict');
const { createHash } = require('node:crypto');
const { execFileSync } = require('node:child_process');
const fs = require('node:fs/promises');
const path = require('node:path');

function checkReleases(releases, previous, tags = []) {
    assert.ok(Array.isArray(releases) && releases.length, 'Missing webR releases');
    assert.deepEqual(releases.slice(0, previous.length), previous, 'Keep all previous webR releases');
    const seen = new Set();
    for (const { sourceRevision, sha256, webR, r } of releases) {
        assert.match(sourceRevision, /^[a-f0-9]{40}$/);
        assert.match(sha256, /^[a-f0-9]{64}$/);
        assert.match(webR, /^\d+\.\d+\.\d+$/);
        assert.match(r, /^\d+\.\d+\.\d+$/);
        assert.ok(!seen.has(sha256), 'Duplicate webR release ' + sha256);
        seen.add(sha256);
    }
    // Check published tags even on deploys that didn't change the manifest.
    for (const tag of tags) {
        if (/^webr-[a-f0-9]{64}$/.test(tag)) {
            assert.ok(seen.has(tag.slice(5)), 'Missing published webR release ' + tag);
        }
    }
}

async function mirror(releases, directory, download = fetch) {
    checkReleases(releases, []);
    await fs.mkdir(directory, { recursive: true });
    for (const { sha256 } of releases) {
        const url = 'https://github.com/REditorSupport/languageserver/releases/download/webr-' +
            sha256 + '/languageserver.tgz';
        const response = await download(url, { signal: AbortSignal.timeout(120000) });
        if (!response.ok) throw new Error('HTTP ' + response.status + ' from ' + url);
        const bytes = Buffer.from(await response.arrayBuffer());
        assert.equal(createHash('sha256').update(bytes).digest('hex'), sha256, 'Invalid SHA-256 for ' + url);
        await fs.writeFile(path.join(directory, sha256 + '.tgz'), bytes);
    }
    await fs.writeFile(path.join(directory, 'releases.json'), JSON.stringify(releases, null, 2) + '\n');
}

module.exports = { checkReleases, mirror };
if (require.main === module) {
    const releases = require('./releases.json');
    if (process.argv[2] === '--check') {
        const previous = require(path.resolve(process.argv[3]));
        // A queued run builds its own commit. A newer pin may already have
        // a tag by the time this run starts, even though it wasn't in that commit.
        checkReleases(releases, previous);
        assert.ok(releases.length <= previous.length + 1, 'Add only one webR build per PR');
    } else {
        const tags = execFileSync('git', ['tag', '--list', 'webr-*'], { encoding: 'utf8' }).split('\n');
        checkReleases(releases, [], tags);
        mirror(releases, process.argv[2]).catch(error => {
            console.error(error);
            process.exitCode = 1;
        });
    }
}
