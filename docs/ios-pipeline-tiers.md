# HannaH iOS Pipeline — Four Memory Tiers

The Swift + Metal side of HannaH moves pixels across four memory tiers between the camera sensor and the final GIF. Each tier has its own primitives, its own concurrency model, and its own failure modes. This doc is the reference for how they compose.

## Tier 0 — Sensor → CPU-visible pixel buffer (data-to-memory)

**What it does.** `AVCaptureSession` drives the camera hardware at 1024² / 20 fps. Each sampled frame is delivered as a `CMSampleBuffer` to `AVCaptureVideoDataOutputSampleBufferDelegate.captureOutput(_:didOutput:from:)`. We extract the backing `CVPixelBuffer` (NV12 / 420 YCbCr 8-bit full range) and call `RingDriver.ingest(_:timestamp:)`.

**What it requires.**

- `AVCaptureDevice` with a format ≥ 1024² and 20 fps support (`CameraManager.pickFormat`).
- `AVCaptureVideoDataOutput` with `kCVPixelFormatType_420YpCbCr8BiPlanarFullRange` and `alwaysDiscardsLateVideoFrames = true` — we *want* to drop late frames, not queue them.
- A `DispatchQueue` with `.userInteractive` QoS for the delegate callback.
- Actor-safe hand-off: `RingDriver.ingest` is `nonisolated`; it spawns a `Task` that hops into the `Ring<SendableFrame>` actor for the push, then back to the `@MainActor` to update observable state and run the `onStep` callback.
- Strong refs: `CVPixelBuffer` is refcounted; anything that outlives the callback must retain it. `SendableFrame` is the `@unchecked Sendable` wrapper used to cross isolation domains.
- Observability: `CameraManager` publishes `CameraSessionState` on its `sessionStateStream`; `AppEnvironment.bootstrap()` forwards every yield into `env.sessionState` for the `SessionStateBanner` view. Interruption / authorization-denied / runtime-error notifications are funneled through the same enum.

**Gotchas.** The CMTime presentation timestamp is the only clock we trust. `kCVPixelBufferIOSurfacePropertiesKey` in the attributes dictionary is mandatory if we want zero-copy Metal interop later.

## Tier 1 — `CVPixelBuffer` → `MTLTexture` (data-to-GPU, zero-copy)

**What it does.** `CVMetalTextureCacheCreateTextureFromImage` wraps a `CVPixelBuffer` plane as an `MTLTexture` without allocation or copy. The Y plane becomes an `r8Unorm` texture; the CbCr plane becomes `rg8Unorm`.

**What it requires.**

- A long-lived `CVMetalTextureCache` (owned by `MetalContext`).
- `IOSurface`-backed `CVPixelBuffer` (guaranteed when `kCVPixelBufferIOSurfacePropertiesKey` is in the create-attributes, which AVFoundation sets).
- One `CVMetalTexture` wrapper per plane per frame; the `MTLTexture` is valid until the wrapper is released.

**Gotchas.** The returned `MTLTexture` is *shared* with the CPU-side buffer — do **not** write to it from a Metal kernel. Always compute *out* of the wrapped texture into a `.storageMode = .private` destination.

## Tier 2 — GPU → GPU (memory-to-memory Metal)

**What it does.** All the interesting work. `MTLComputeCommandEncoder` chains kernels that read one texture/buffer and write another, all in video memory. The current `PyramidEngine` is the canonical example: NV12 → Oklab L0 → mean-downsample × 6 → Bayer dither + nearest-palette assign × 6.

**What it requires.**

- One `MTLComputePipelineState` per kernel, built once at init from a named function in the default `MTLLibrary`.
- Intermediate textures allocated with `.storageMode = .private` so they live on the GPU only. Output textures destined for CPU inspection (e.g. the L6 fingerprint) use `.storageMode = .shared`.
- A threadgroup layout consistent with the kernel (default: 16×16 threads per group, grid rounded up).
- Command-buffer discipline: build on the main actor, commit to the shared `MTLCommandQueue`, optionally `waitUntilCompleted()` when the next stage needs the result on the CPU.
- For buffers that aggregate across frames (e.g. `GroupFingerprintBuffer`): a single long-lived `MTLBuffer` with a layout known to both sides; blit per-frame results into slot-offsets with `MTLBlitCommandEncoder.copy(from:sourceSlice:…,to:destinationOffset:…)`.

**Gotchas.** Resource hazards between non-overlapping dispatches in the same encoder are handled by Metal *if* the texture is private and the encoder is the same — crossing encoders or using shared-storage textures requires an explicit `MTLFence` or waiting on the command buffer. Threadgroup size limits depend on the kernel's register usage; stay at 16×16 until profiling says otherwise.

## Tier 3 — GPU → CPU (memory-to-Swift)

**What it does.** Surface GPU-computed data to Swift for UI, encoding, and analysis. Two patterns:

- `.storageMode = .shared` resources: once the command buffer completes, `buffer.contents()` / `texture.getBytes(...)` returns a pointer/bytes that the CPU can read directly (no blit). Fastest for small data (tens of KB).
- `.storageMode = .private` + blit-to-shared: copy the private texture into a shared staging buffer inside the same command buffer. Necessary for data that must stay on the GPU for perf but is occasionally inspected.

**What it requires.**

- A stable memory layout agreed between the kernel writer and the Swift reader (e.g. `UInt8` row-major, or `SIMD4<Float>` packed).
- `bindMemory(to:capacity:)` on the raw pointer for typed access.
- Concurrency: the CPU must wait for the command buffer to complete (`waitUntilCompleted()` or `addCompletedHandler`) before reading; reading early is UB.

**Gotchas.** `.storageModeShared` has higher latency than `.storageModePrivate` on discrete GPUs — on Apple Silicon the unified memory architecture makes it cheap, but we should still keep shared resources small. The `MTLTexture.getBytes` call is synchronous; `MTLBuffer.contents()` is a pointer and does not imply synchronisation.

## The two buffer ideas

### `Ring<F>` (Tier 0/3 boundary, CPU-visible)

The unified ring actor in `HannaH/Camera/Ring.swift` — a Swift port of `Hannah.Ring`. One structure holds two clocks:

- **Live clock** — a 4-slot rolling window advanced by every pushed frame. `phase` counts 0..3 and wraps. `liveWindow()` returns the 4 most recent frames oldest-first once the ring has filled; `latest()` returns just the newest. The slot at `phase==0` is the group boundary — the clock edge for the iOS BoxVotes dispatch and the instant at which `.armed` transitions to `.recording(0,0)`.
- **REC clock** — lazy. `capture` is `nil` while `RecState == .idle`; populated at `.armed → .recording(0,0)` on the next `phase==0`; appended to on every subsequent push until the transition to `.done` at exactly 64 frames.

`RingStepEvent` is the return value of `stepLive` — `{ phase, groupBoundary, state, finishedCapture }`. Consumers hook `RingDriver.onStep` (a `@MainActor` closure) to react without polling. This is how `PipelinePump` drives the pyramid per frame and the box-votes at every group boundary.

Replaces the deleted `FrameRing` (64-slot capture-only) + `PreviewRing` (4-slot live-only) split. The old double-ring existed to keep preview updating while the capture ring paused on snapshot; under the re-spine, capture pause is implicit in `RecState` and the preview keeps flowing throughout.

### `GroupFingerprintBuffer` (Tier 2/3 boundary, GPU-shared)

A single 1 KB `MTLBuffer` holding four 16×16 `UInt8` fingerprint slots. A blit-based write path (`writeSlot(_:from:commandBuffer:)`) copies a per-frame `r8Uint` L6 fingerprint texture into slot `i`; a CPU read path (`readSlot`, `readAll`) returns `[UInt8]` for Swift-side aggregation. This is the feeder for the Metal kernel that runs `PaletteJourney.buildBoxVotes` across a 4-frame group — all four fingerprints addressable from one `MTLBuffer` binding.

Together, `Ring` + `GroupFingerprintBuffer` span the three boundaries that matter:

| Buffer | Source tier | Destination tier | Role |
|---|---|---|---|
| `Ring.live` | Tier 0 (camera) | Tier 1 (Metal wrap) | 4-slot rolling `CVPixelBuffer` window. Feeds `FrameStrip` (UI) and `PyramidEngine` (via `PipelinePump.onStep`). |
| `Ring.capture` | Tier 0 (camera) | Tier 3 (Swift CPU) | 64-slot capture vector, allocated only during `RecState == .recording`. Read as `CaptureSnapshot` on `.done`. |
| `GroupFingerprintBuffer` | Tier 2 (Metal kernels) | Tier 3 (Swift UI / spec) | Holds per-frame L6 fingerprints for cross-frame aggregation. |
