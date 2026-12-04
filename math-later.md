# Later: MathJax loading

Deferred.
Site `math` and front-matter `math` stay stored, round-tripped, and unread.
Both default to false.
MathJax still loads on every page, including when the flag is false.
Published HTML does not change.
This note is the later look, not this cleanup.

## Enabling math everywhere

Does that cost efficiency?
The script installs `$...$` as inline math.
It is on every HTML page, including a page that never writes math.
The later look is whether that cost is the one to keep.

## Loading it selectively

Or load MathJax only where a page asks for it.
Nothing reads the flags, so `math: false` is not honored.
`math: true` appears on notes.
No site file sets `math`.
A selective load is a later change, and it has to say what the stored flags mean.

## Transclusion

A transcluded fragment must not drop MathJax the host needs.
It must not assume the fragment's own flag is the whole page.
The host is the page the reader loads.
A fragment marked false can sit in a host that uses `$...$`.
A fragment that uses math can sit in a host whose own flag is false.
The script follows the composed page, not one included file.
