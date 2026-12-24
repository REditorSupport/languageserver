"""Build a deterministic webR-indexed tarball from the installed R package."""
import gzip
import io
import json
import struct
import sys
import tarfile

source = io.BytesIO(sys.stdin.buffer.read())
data = io.BytesIO()
entries = []
with tarfile.open(fileobj=source, mode="r:") as source_tar, tarfile.open(
    fileobj=data, mode="w", format=tarfile.USTAR_FORMAT
) as bundle:
    for original in sorted(source_tar.getmembers(), key=lambda member: member.name):
        if not original.isfile():
            continue
        member = tarfile.TarInfo(original.name)
        member.size = original.size
        member.mode = 0o755 if "/libs/" in original.name else 0o644
        start = bundle.offset + tarfile.BLOCKSIZE
        bundle.addfile(member, source_tar.extractfile(original))
        entries.append({
            "filename": "/" + original.name.split("/", 1)[1],
            "start": start,
            "end": start + original.size,
        })
    index = json.dumps({
        "files": entries,
        "gzip": True,
        "remote_package_size": bundle.offset + 2 * tarfile.BLOCKSIZE,
    }, separators=(",", ":")).encode()
    index_block = bundle.offset // tarfile.BLOCKSIZE + 1
    meta = tarfile.TarInfo(".vfs-index.json")
    meta.size = len(index)
    bundle.addfile(meta, io.BytesIO(index))
    end = bundle.offset

# Python 3.15 changed gzip's default compression level. Keep published bytes stable.
with gzip.GzipFile(filename="", fileobj=sys.stdout.buffer, mode="wb", mtime=0, compresslevel=9) as archive:
    archive.write(data.getbuffer()[:end])
    archive.write(bytes(2 * tarfile.BLOCKSIZE))
    # webR looks up the JSON file using the last 16 bytes of the uncompressed stream.
    archive.write(b"webR" + bytes(4) + struct.pack(">II", index_block, len(index)))
