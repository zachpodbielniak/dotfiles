# ACE-Step (acestep.cpp ace-server, Vulkan) Container

The local music model behind szzl's `ai.*` commands (`ai.play lofi`):
[ACE-Step 1.5](https://github.com/ace-step/ACE-Step-1.5) served by
[acestep.cpp](https://github.com/ServeurpersoCom/acestep.cpp)'s `ace-server`,
built with the **Vulkan** backend for lt-zach's **Radeon 890M** (Strix Point iGPU).

Used by `.config/containers/systemd/ace-step-lt-zach.container`, which references
the image by name and therefore requires it to be built locally first.

## Why build it here

acestep.cpp publishes source and build scripts, but no container image. Vulkan
through Mesa's RADV is the simplest backend on an AMD iGPU (no ROCm, no
`/dev/kfd`), so the image is upstream's own `cmake -DGGML_VULKAN=ON` build on
Fedora (for a current Mesa), with ggml linked statically
(`-DBUILD_SHARED_LIBS=OFF`) so the runtime stage holds one binary.

## Building

```bash
just build-ace-step-vulkan
```

Or directly:

```bash
podman build -t localhost/ace-step-vulkan:latest .
```

The acestep.cpp commit is pinned by `ACESTEP_REF` in the Containerfile; bump it
(or pass `--build-arg ACESTEP_REF=<sha>`) and rebuild to update.

## Running

```bash
systemctl --user daemon-reload
systemctl --user start ace-step-lt-zach
journalctl --user -u ace-step-lt-zach -f      # the first start downloads ~7.7 GB
curl -s http://127.0.0.1:8085/health          # {"status":"ok"} once it listens
```

Then point szzl at it (`~/.config/szzl/config.yaml`):

```yaml
ai:
  url: http://127.0.0.1:8085
```

and `szzl ctl ai.play lofi`.

## How the container works

- The entrypoint (`ace-step-start`) runs upstream's `models.sh` against the
  `/models` volume (`~/.data/ace-step/models`), which fetches any missing GGUF
  file with the `hf` CLI (`huggingface_hub`, pinned in `requirements.txt`) and
  skips the ones it has, then `exec`s `ace-server --models /models --host 0.0.0.0
  --port 8085 --device Vulkan0` plus the unit's `Exec=` arguments.
- Default weights (Q8_0): `vae-BF16.gguf`, `Qwen3-Embedding-0.6B-Q8_0.gguf`,
  `acestep-5Hz-lm-4B-Q8_0.gguf`, `acestep-v15-turbo-Q8_0.gguf`. Choose others
  with `Environment=ACE_MODELS_ARGS=--lm 1.7B` (or `--quant Q6_K`, `--sft`, ...).
- `GGML_VK_VISIBLE_DEVICES=0` is baked in: Mesa also exposes `llvmpipe` (a
  software rasterizer) as a Vulkan device, and landing on it would look like
  GPU offload at CPU speed.
- The unit passes `--keep-loaded`: the 890M shares system RAM, so the LM, DiT
  and VAE stay resident instead of swapping per request.

## Notes and pitfalls

- **Port 8085, not 8080**: 8080 is `ace-server`'s built-in default but
  nginx-private's port on this host.
- **No authentication**: `ace-server` has no API key option. Like ollama, it is
  published on loopback and the tailnet address only.
- The image is **not** pushed to a registry; `podman auto-update` cannot manage
  it. Rebuild after bumping `ACESTEP_REF`.
- Triage a CPU-speed generation with `vulkaninfo --summary` inside the
  container (`podman exec -it systemd-ace-step-lt-zach vulkaninfo --summary`
  needs `vulkan-tools`; or run with `Environment=ACE_DEVICE=CPU` to compare).
