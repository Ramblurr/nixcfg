# AGENTS.md

The authoritative instructions for the `nixcfg` and `nixcfg-private` repository pair are in `~/nixcfg-private/AGENTS.md`.
Read and follow that file before work in this repository.
Never commit to `main` here: changes land only through the land queue. Read the "Landing changes" section of `~/nixcfg-private/AGENTS.md` before your first commit.

When adding a host to chained Zrepl replication, exclude snapshotless receive-root containers from onward exports and explicitly include the backed-up descendants. Check selection with `zrepl test filesystems` and verify successful replication at the final receiver; a successful first hop does not prove offsite coverage.
