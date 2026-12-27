# The two images on each of Docker's image stores

What `docker image inspect` printed of the run image and the proxy image that `sandbox/images.json` pinned at the time, each built from the pinned flake on two hosts. These are the fixtures of FTP's TypeScript prototype (`test/fixtures/images/`), each written here on one line.

| Files | Engine | `Id` |
|---|---|---|
| `classic-run.json`, `classic-proxy.json` | Docker 28.5.0, the classic image store (overlay2) | the SHA-256 of the image's configuration, which `sandbox/images.json` pinned |
| `containerd-run.json`, `containerd-proxy.json` | Docker 29.10.1, the containerd image store | the digest of the image's manifest |

The containerd image store also leaves out the configuration's empty fields, where the classic one prints them empty. Each file keeps `Id`, `RepoTags`, `RepoDigests`, `Architecture`, `Os`, `Size`, `Config`, `RootFS` and `Descriptor` as they were printed, and leaves out the host's storage paths and times.
