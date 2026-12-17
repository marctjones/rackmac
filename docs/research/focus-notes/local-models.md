# Local open-weight models and runtimes for private note-app tasks (state as of 16 December 2026)

Scope: small offline text tasks inside a note-taking app (a "what was I about to do" one-liner, chat/email-to-task JSON extraction, action items from meeting notes, three tiny first steps, semantic search embeddings) on (1) an Apple M5 Mac with 24 GB unified memory and (2) a Windows 11 ThinkPad with 32 GB RAM and no discrete GPU (CPU unknown: Intel Core Ultra, AMD Ryzen AI or Snapdragon X).

Method note: about 18 searches and fetches. Primary sources fetched: Apple ML Research M5/MLX post, Ollama MLX blog, Google Gemma 4 blog, Qwen4 Hugging Face card, Artificial Analysis Qwen3.5 small-model article, Ollama structured-output docs (search summary). Several December 2026 facts come only from aggregators and are flagged. The researcher's own training data ends mid-2026, so anything not re-checked here is marked.

## 1. Which small and mid-size open-weight models are current (late 2026)?

### Takeaway
The practical, permissively licensed (Apache 2.0) choices are the Qwen3.5 small dense models (0.8B/2B/4B/9B, March 2026), Gemma 4 (E2B/E4B edge models and a 26B-A4B MoE, April 2026, now Apache 2.0), and gpt-oss-20b (MoE, 2025). The newest notable release is Qwen4-35B-A3B (3-4 December 2026, Apache 2.0), but its true footprint is larger than the name suggests and it is too new to have independent local benchmarks.

### Cited Findings
- Qwen3.5 small series: four dense models, 0.8B, 2B, 4B and 9B, released 2 March 2026, Apache 2.0, on Hugging Face and ModelScope, aimed at on-device use — [NYU Shanghai RITS summary](https://rits.shanghai.nyu.edu/ai/qwen-3-5-small-models-9b-parameters-that-beat-120b/); [VentureBeat](https://venturebeat.com/technology/alibabas-small-open-source-qwen3-5-9b-beats-openais-gpt-oss-120b-and-can-run)
- Qwen3.5 small specs: dense, native vision, 262K context, Apache 2.0, hybrid thinking/non-thinking. 4-bit memory: 9B about 6 GB, 4B about 3 GB, 2B and 0.8B under 2 GB — [Artificial Analysis](https://artificialanalysis.ai/articles/qwen3-5-small-models)
- Artificial Analysis Intelligence Index (reasoning): Qwen3.5 9B = 32, 4B = 27, 2B = 16, 0.8B = 9; compare Qwen3 4B 2507 = 18, Nemotron Nano 9B V2 = 15, Qwen3 VL 8B = 17 — [Artificial Analysis](https://artificialanalysis.ai/articles/qwen3-5-small-models)
- Hallucination on AA-Omniscience (knowledge recall) is very high for small models: Qwen3.5 4B 80% hallucination rate, 9B 82% — [Artificial Analysis](https://artificialanalysis.ai/articles/qwen3-5-small-models)
- Alibaba claims Qwen3.5-9B is near gpt-oss-120b; independent coverage is more mixed (weaker on reasoning and coding) — [VentureBeat](https://venturebeat.com/technology/alibabas-small-open-source-qwen3-5-9b-beats-openais-gpt-oss-120b-and-can-run); [NYU Shanghai RITS](https://rits.shanghai.nyu.edu/ai/qwen-3-5-small-models-9b-parameters-that-beat-120b/)
- Later Qwen releases in 2026: Qwen3.5 medium series (Feb 2026, includes Qwen3.5-35B-A3B), Qwen3.6-27B (April 2026), Qwen-3.7 Max (May 2026, API) — [Gigazine](https://gigazine.net/gsc_news/en/20260226-qwen-3-5-medium-model-series); [Product Hunt Qwen launches](https://www.producthunt.com/products/qwen3/launches)
- Gemma 4: released 2 April 2026 in E2B, E4B (effective 2B/4B, 128K context), 26B MoE with 3.8B active (256K context) and 31B dense. Licence is Apache 2.0, a change from earlier Gemma terms. Google claims native function calling, structured JSON output and system instructions. Day-one support in Ollama, llama.cpp, MLX and LM Studio. No RAM figures given for the edge models — [Google blog](https://blog.google/innovation-and-ai/technology/developers-tools/gemma-4/); [The Decoder](https://the-decoder.com/googles-gemma-4-is-now-available-with-apache-2-0-licensing-for-the-first-time/)
- Qwen4-35B-A3B: first open-weight Qwen4 model, Hugging Face card public about 3-4 December 2026, Apache 2.0, 35B total / 3B active plus a 20B n-gram embedding table and 2B multi-token-prediction head (Hub metadata lists 57B params), 1M-token context, image input, thinking ON by default (reasoning_effort "high"; can be set "off"). Lists llama.cpp, Ollama, mlx-vlm, LM Studio quants for local use; gives no memory figures. The card's citation says "Qwen3.8-Next", a naming inconsistency — [Hugging Face model card](https://huggingface.co/Qwen/Qwen4-35B-A3B); [CellCog summary](https://cellcog.ai/blog/qwen4-35b-a3b/)
- Other December 2026 open-weight releases (aggregator list, not individually verified): Aleph Alpha Bienenelfe-Mini (11.9B total / 0.65B active MoE, Apache 2.0, 12 Dec), NVIDIA Nemotron 3.5 Decision 8B (OpenMDW-1.1, a routing/decision model, not general chat), Zyphra ZAYA1.5-8B-Diffusion (Apache 2.0), Microsoft Sico-GUI 0.8B-9B (MIT, GUI agents), Amazon Ergo (1.1T coding model). No new Llama, Mistral, Phi, gpt-oss or Gemma releases in 1-16 December — [BeevR December 2026 list](https://beevr.ai/blog/ai-model-releases-december-2026); [TechCrunch on Ergo](https://techcrunch.com/2026/12/01/amazon-releases-its-first-open-weight-model-ergo-to-protect-enterprise-exhaust/)
- Mistral's most recent small model seen in this research: Ministral 3 (3B/8B; "Ministral-3-3B-Instruct-2512" = December 2025) — [Lunar Lake benchmark blog](https://blog-data-d05.pages.dev/posts/2025-12-07_local-llm-benchmark-on-intel-lunar-lake-133c39f10455); [Artificial Analysis](https://artificialanalysis.ai/articles/qwen3-5-small-models)
- Microsoft's Phi-4-mini is the reference small model in AMD's April 2026 NPU guide (i.e., still the Phi model used for Windows NPU paths) — [AMD developer article](https://amd.com/en/developer/resources/technical-articles/2026/ai-model-deployment-using-windows-ml-on-amd-npu.html)

### Inferences
- For the four generative tasks (short, extraction-style, no world knowledge needed), a 4B-class model (Qwen3.5-4B or Gemma 4 E4B) is the sweet spot: about 3 GB at 4-bit, good instruction following, Apache 2.0. Use the 9B (Qwen3.5-9B) or a 3-4B-active MoE (Gemma 4 26B-A4B, gpt-oss-20b) as an optional "better quality" tier.
- The high hallucination rates on knowledge recall reinforce a design rule: only ask the model to restate or extract from the given text, never to supply facts, and always show the source text alongside.
- Turn thinking/reasoning off for these tasks (Qwen hybrid models and Qwen4 default to thinking). Thinking adds hundreds of tokens of latency for no benefit on a one-line summary.
- Qwen4-35B-A3B is too new (two weeks old) and, with 57B stored parameters, almost certainly too large for a 24 GB Mac at 4-bit (roughly 30 GB by simple arithmetic). Treat it as "watch", not "ship".
- Ship model choice as a swappable setting; this field turns over every 3-6 months (Qwen3 to 3.5 to 4 within 2026).

### Gaps
- No primary source fetched for gpt-oss-20b in this session (released August 2025, Apache 2.0, MoE about 21B total / 3.6B active per OpenAI's announcement as of the researcher's training data; confirm at [OpenAI](https://openai.com/index/introducing-gpt-oss/)). Whether OpenAI shipped a gpt-oss successor in H2 2026 was not found.
- No evidence found of any Llama release after Llama 4 (April 2025) or a newer Phi generation in 2026; did not confirm absence.
- No independent instruction-following (IFBench/IFEval) or JSON-extraction scores were found for Qwen3.5-4B vs Gemma 4 E4B head-to-head. The app should run its own small eval on sample (non-confidential) emails and meeting notes.

## 2. Do few-active-parameter MoE models run usefully on a 32 GB CPU-only laptop and a 24 GB Mac?

### Takeaway
On the 24 GB M5 Mac, gpt-oss-20b (about 12 GB) fits comfortably and Qwen3-30B-A3B-class models (about 17 GB at 4-bit) fit only if little else is running. On a 32 GB CPU-only laptop, 3B-active MoE models fit in RAM and should be usable for background jobs, but no credible measured CPU-only laptop numbers were found.

### Cited Findings
- Apple measured on a MacBook Pro M5 with 24 GB, mlx_lm, 4096-token prompt, 128 tokens out: memory used Qwen3-1.7B BF16 4.40 GB; Qwen3-8B 4-bit 5.61 GB; Qwen3-14B 4-bit 9.16 GB; gpt-oss-20b MXFP4 12.08 GB; Qwen3-30B-A3B 4-bit 17.31 GB — [Apple Machine Learning Research, 19 Nov 2025](https://machinelearning.apple.com/research/exploring-llms-mlx-m5)
- Same post: M5 vs M4 time-to-first-token speedups of 3.3x-4.1x (GPU Neural Accelerators, need macOS 26.2+), generation speedups 19-27%; M5 memory bandwidth 153 GB/s vs 120 GB/s; TTFT under 10 s for a dense 14B and under 3 s for the 30B MoE at a 4096-token prompt — [Apple ML Research](https://machinelearning.apple.com/research/exploring-llms-mlx-m5)
- Ollama's MLX engine announcement recommends "more than 32GB of unified memory" for the preview, benchmarking Qwen3.5-35B-A3B NVFP4: decode 112 tok/s, prefill 1,810 tok/s (vs 58 and 1,154 on the older Q4_K_M engine); chip not named — [Ollama blog, 30 Mar 2026](https://ollama.com/blog/mlx-apple-silicon)
- llm-benchmark.de (user-submitted) lists gpt-oss-20b at 74.4 tok/s on Ryzen AI Max+ 395 and 111.1 tok/s on Ryzen 9 7945HX, but does not say whether CPU-only or GPU-accelerated — [llm-benchmark.de](https://llm-benchmark.de/benchmark/run-20260922-115731-433d6d)
- Intel Lunar Lake (Core Ultra 258V) with llama.cpp: Vulkan "underwhelming"; SYCL prefill about 2x M1 Pro, but token generation "comparable to the three-year-old M2"; IPEX-LLM appears stalled — [Lunar Lake benchmark blog, Dec 2025](https://blog-data-d05.pages.dev/posts/2025-12-07_local-llm-benchmark-on-intel-lunar-lake-133c39f10455)
- AMD claims Ryzen AI 300 is up to 27% faster than Lunar Lake in LM Studio token generation (vendor claim) — [Tom's Hardware](https://www.tomshardware.com/pc-components/cpus/ryzen-ai-300-takes-big-wins-over-intel-in-llm-ai-performance-up-to-27-percent-faster-token-generation-than-lunar-lake-in-lm-studio)

### Inferences
- 24 GB Mac: macOS by default only lets the GPU wire part of unified memory (commonly about two-thirds to three-quarters on this size of machine; not verified in this session), and the user also runs Office, browser, Webex. Practical budget for a model is about 6-12 GB. Recommended default: a 4B dense model at 4-bit (about 3 GB) resident; optional gpt-oss-20b or Gemma 4 26B-A4B (est. 13-16 GB at 4-bit) loaded on demand and unloaded after use. Avoid 30B+ MoE as a default on 24 GB.
- Rough speed for the M5 (inference from bandwidth, since Apple gives only ratios): token generation is memory-bandwidth bound; 153 GB/s divided by about 2.5 GB read per token for a 4B 4-bit model suggests a ceiling near 50-60 tok/s, so a one-line (about 30-token) note finishes in about 1 second after prefill. Prefill of a 2,000-character input (about 500 tokens) should be well under a second on M5.
- 32 GB CPU-only laptop: memory is not the constraint (an MoE at about 12-17 GB fits), bandwidth is. With LPDDR5x around 100-135 GB/s theoretical, a 3-4B-active MoE at 4-bit (about 2 GB read per token) suggests very roughly 15-35 tok/s generation, and a 4B dense model similar; prefill on CPU is the slow part (est. tens to low hundreds of tok/s), so a 500-token input could take several seconds. Fine for background jobs, too slow for anything that blocks typing. These are estimates; measure on the actual machine with llama-bench.
- Snapdragon X uses an ARM CPU; llama.cpp has ARM-optimised CPU kernels, and that path is generally the most reliable there (inference; not verified with a benchmark in this session).

### Gaps
- No credible, hardware-stated, CPU-only tokens/s for Core Ultra, Ryzen AI 300 or Snapdragon X with Qwen3-30B-A3B, gpt-oss-20b or a 4B model were found. The llama.cpp Vulkan discussion thread is the best place to look — [llama.cpp #10879](https://github.com/ggml-org/llama.cpp/discussions/10879).
- Apple's post gives absolute tok/s only in a figure not readable here.

## 3. Runtimes: Ollama, llama.cpp, MLX, LM Studio, and Windows NPUs

### Takeaway
Ollama is the simplest single dependency on both platforms: a local HTTP API with JSON-schema structured output, an MLX engine on Apple silicon since 2026, and a llama.cpp engine elsewhere. NPUs on Windows are reachable through Microsoft Foundry Local / Windows ML, but with a narrow curated model list; for a 32 GB laptop without a dGPU, llama.cpp on CPU (or Vulkan iGPU on AMD) is the dependable path.

### Cited Findings
- Ollama structured outputs: pass a JSON schema in the `format` field (or `response_format` with `json_schema` on the OpenAI-compatible endpoint); works with Pydantic/Zod schemas. Docs note some models handle it better than others; responses should still be validated. Introduced December 2024 — [Ollama docs](https://docs.ollama.com/capabilities/structured-outputs); [Ollama blog](https://ollama.com/blog/structured-outputs)
- Ollama on Apple silicon moved to MLX: preview in 0.19 (31 March 2026); secondary sources say v0.30.0 (13 May 2026) made MLX the default, with llama.cpp still used alongside; unsupported models reportedly fall back to Metal — [Ollama blog](https://ollama.com/blog/mlx-apple-silicon); [MacRumors](https://macrumors.com/2026/03/31/ollama-now-runs-faster-apple-silicon-macs/); [dev.to (secondary)](https://dev.to/jovan_chan_9500711396d4e6/ollama-v030-on-apple-silicon-what-the-stable-mlx-release-actually-changed-from-the-preview-25h7); [Ollama MLX performance post, June 2026](https://registry.ollama.ai/blog/mlx-performance)
- MLX / mlx-lm runs on all Apple silicon (`pip install mlx`); M5 Neural Accelerator use requires macOS 26.2+ — [Apple ML Research](https://machinelearning.apple.com/research/exploring-llms-mlx-m5)
- Gemma 4 has day-one support in Ollama, llama.cpp, MLX and LM Studio; Qwen4-35B-A3B lists llama.cpp, Ollama, Unsloth, mlx-vlm and LiteRT-LM for local use — [Google blog](https://blog.google/innovation-and-ai/technology/developers-tools/gemma-4/); [Qwen4 card](https://huggingface.co/Qwen/Qwen4-35B-A3B)
- Foundry Local v0.7 added Intel and AMD NPU support on Windows 11; it auto-detects NPU/GPU/CPU and downloads execution providers via Windows ML; Qualcomm worked with Microsoft to optimise LLMs for the Snapdragon NPU (QNN) — [Microsoft Foundry blog](https://devblogs.microsoft.com/foundry/foundry-local-meets-more-silicon/); [Qualcomm](https://www.qualcomm.com/developer/blog/2025/09/accelerate-ai-apps-windowsml-on-snapdragon-x-elite-devices)
- AMD (April 2026): LLMs run on the AMD NPU via Foundry Local or Windows ML with ONNX Runtime GenAI; its worked example is phi-4-mini — [AMD](https://amd.com/en/developer/resources/technical-articles/2026/ai-model-deployment-using-windows-ml-on-amd-npu.html)
- Intel's Windows ML execution provider uses OpenVINO to target CPU, GPU or NPU on Core Ultra — [Intel](https://www.intel.com/content/www/us/en/developer/articles/guide/windows-ml-support.html)
- Windows ML reportedly adds experimental llama.cpp support for GGUF models; Foundry Local 1.2.0 reportedly moved to Windows ML 2.0 (date unconfirmed) — [search summary of Microsoft Foundry on Windows blog](https://devblogs.microsoft.com/foundry-on-windows)

### Inferences
- Recommended architecture: the app talks to one local OpenAI-compatible or Ollama HTTP endpoint on 127.0.0.1 and does not care which runtime is behind it. Default to Ollama on both OSes; allow LM Studio or llama.cpp `llama-server` (also OpenAI-compatible with JSON-schema/grammar constraints) as alternatives.
- Use schema-constrained decoding for the email-to-task and action-item tasks, then still validate in the app and show results as editable suggestions, never auto-filed facts.
- NPUs: practical only through Foundry Local with its curated models (e.g., Phi-4-mini); good for battery-friendly background jobs if the user's laptop has one, but not a general "any GGUF" path in late 2026. Treat as an optional later backend.

### Gaps
- No current official compatibility matrix of which LLMs run on each Windows NPU was found.
- No measured NPU vs CPU tokens/s for these laptops was found.

## 4. Embedding models for semantic search over a few thousand Markdown notes

### Takeaway
Qwen3-Embedding-0.6B (Apache 2.0) is the best-supported small local text-embedding model; EmbeddingGemma (308M) is the lighter option. A few thousand notes is a tiny index: any of these will embed it in minutes and search it instantly with a flat in-memory or SQLite vector table.

### Cited Findings
- EmbeddingGemma (308M, encoder adapted from Gemma 3) reports state of the art on MTEB Multilingual v2, English v2 and Code among models under 500M parameters, and keeps its lead under quantisation and truncated (Matryoshka) output dimensions — [EmbeddingGemma paper, arXiv 2509.20354](https://arxiv.org/abs/2509.20354)
- Qwen3-Embedding-0.6B lags only the best baseline (Gemini-Embedding) in its paper; MTEB Multilingual about 64.3 for 0.6B and 70.58 for 8B — [Qwen3 Embedding paper, arXiv 2506.05176](https://arxiv.org/abs/2506.05176); [SurrealDB comparison](https://surrealdb.com/blog/embedding-models-comparison)
- Reported EmbeddingGemma 2 (October 2026): multilingual 61.36 vs Qwen3-Embedding-0.6B 64.34; code 78.68 vs 75.42. Parameter count reported inconsistently (744M vs 270M); not confirmed against Google's own report — [regolo.ai](https://regolo.ai/embeddinggemma-2-vs-qwen3-embedding-benchmarks/); [FourWeekMBA](https://fourweekmba.com/ai-google-paper-embeddinggemma-2-trails-qwen-on-text-not-code/)
- December 2026 embedding releases are specialised: Tencent WeMM-Embedding-Omni (multimodal, 0.9B-35B, Apache 2.0), Ai2 SPECTER3 (papers/patents) — [BeevR](https://beevr.ai/blog/ai-model-releases-december-2026)

### Inferences
- Recommend Qwen3-Embedding-0.6B (Apache 2.0) as default; EmbeddingGemma as a smaller alternative (check its licence: the original was released under Gemma terms, not verified here whether re-licensed with Gemma 4). Both are available through Ollama/llama.cpp GGUF in the researcher's knowledge but this was not re-verified.
- Combine with plain keyword search (BM25 / SQLite FTS5) for names, matter numbers and dates, which embeddings handle poorly. Hybrid search is more robust for legal notes.
- Chunk notes by heading/paragraph; re-embed only changed notes, in the background.

### Gaps
- Licence of EmbeddingGemma and EmbeddingGemma 2 not confirmed in this session.
- No measured embedding throughput on M5 or laptop CPUs found.

## 5. Licences for commercial/work use

### Takeaway
Apache 2.0 models (Qwen3.5, Qwen4, Gemma 4, gpt-oss) are the cleanest for use at work and for shipping inside an app. Llama licences carry a 700M-MAU clause, an acceptable-use policy, attribution requirements and EU multimodal limits; that is workable for an individual but a needless review item for a Fortune-50 legal department.

### Cited Findings
- Gemma 4 moved to Apache 2.0, a change from Google's earlier, more restrictive Gemma terms — [The Decoder](https://the-decoder.com/googles-gemma-4-is-now-available-with-apache-2-0-licensing-for-the-first-time/); [Google blog](https://blog.google/innovation-and-ai/technology/developers-tools/gemma-4/)
- Qwen3.5 small models and Qwen4-35B-A3B are Apache 2.0 — [Artificial Analysis](https://artificialanalysis.ai/articles/qwen3-5-small-models); [Qwen4 card](https://huggingface.co/Qwen/Qwen4-35B-A3B)
- Llama 4 Community License: licensees whose products exceeded 700M monthly active users need a separate licence at Meta's sole discretion; "Built with Llama" attribution; acceptable use policy; multimodal rights restricted for EU-based entities; not OSI open source; still operative as of May 2026 — [Llama 4 licence text](https://raw.githubusercontent.com/meta-llama/llama-models/main/models/llama4/LICENSE); [ConductAtlas](https://conductatlas.com/platform/meta/llama-community-license-agreement/700-million-mau-threshold-for-separate-license/)
- Nemotron 3.5 Decision 8B uses NVIDIA's OpenMDW-1.1; Amazon Ergo uses a custom licence — [BeevR](https://beevr.ai/blog/ai-model-releases-december-2026)

### Inferences
- The user's employer is a Fortune-50 tech company: it very likely exceeds 700M MAU (inference), which makes Llama a poor default for work use. Prefer Apache 2.0 or MIT models only.
- Separate from model licence: some employers restrict which AI tools may touch confidential/privileged data even when local. The app should present the feature as off by default and let the user confirm with their company's policy.

### Gaps
- gpt-oss licence (Apache 2.0 plus a usage policy, per researcher's training data) not re-fetched.
- Chinese-origin models (Qwen) may be restricted by some corporate or government policies regardless of licence; no source on this user's employer policy, and the December 2026 coverage of Amazon Ergo mentions a "potential China crackdown" — [CNBC](https://www.cnbc.com/2026/12/01/aws-ergo-open-weight-ai-model.html). Worth flagging: Gemma 4 or gpt-oss are U.S.-origin Apache 2.0 alternatives.

## 6. Measured speed and memory on these machine classes

### Takeaway
Credible measured memory figures exist for the M5 24 GB Mac (Apple); absolute speeds for the M5 come mostly as ratios or vendor numbers. For Windows laptops without a dGPU, no credible like-for-like measurements were found.

### Cited Findings
- M5 24 GB (Apple, mlx_lm): see memory table in section 2; M5 is 19-27% faster in generation and up to 4x faster in time-to-first-token than M4 — [Apple ML Research](https://machinelearning.apple.com/research/exploring-llms-mlx-m5)
- Ollama 0.19 MLX on unnamed M5-family Mac (32 GB+ recommended): Qwen3.5-35B-A3B NVFP4 112 tok/s decode, 1,810 tok/s prefill (vendor benchmark) — [Ollama blog](https://ollama.com/blog/mlx-apple-silicon)
- Lunar Lake 258V: token generation comparable to an Apple M2; SYCL prefill strong, Vulkan weak (numbers only in screenshots) — [Lunar Lake benchmark blog](https://blog-data-d05.pages.dev/posts/2025-12-07_local-llm-benchmark-on-intel-lunar-lake-133c39f10455)
- Strix Halo (Ryzen AI Max+ 395, much larger iGPU than a normal ThinkPad) runs an 8B Q4_K_M at about 42 tok/s generation on Vulkan — [Framework community thread](https://community.frame.work/t/amd-strix-halo-ryzen-ai-max-395-gpu-llm-performance-tests/72521)

### Inferences
- Design latency budget: treat the Mac as "interactive" (sub-2-second results for short tasks with a 4B model) and the Windows laptop as "background" (results appear when ready, several seconds, never blocking).
- Build a one-time on-device self-test ("measure this machine") that picks the model size automatically.

### Gaps
- No measured CPU-only Core Ultra / Ryzen AI 300 / Snapdragon X tok/s with stated model and quant found.

## 7. Security and privacy with confidential legal work data

### Takeaway
Local models keep text on the machine, but the local server is itself an attack surface: Ollama had serious unauthenticated memory-leak CVEs in 2026, and hundreds of thousands of instances were exposed on the internet by misconfiguration. Keep the runtime bound to 127.0.0.1, patched, and fed only models from known publishers.

### Cited Findings
- CVE-2026-7482 ("Bleeding Llama"): heap out-of-bounds read in Ollama's GGUF loader, triggerable remotely via /api/create with a crafted file; affects versions before 0.17.1 (fixed 25 Feb 2026, not flagged as security fix in release notes); CVSS 8.8-9.1 depending on source — [Red Hat CVE page](https://access.redhat.com/security/cve/CVE-2026-7482); [Cyera](https://www.cyera.com/de/blog/bleeding-llama-a-critical-memory-leak-in-the-worlds-most-popular-local-ai-platform); [The Hacker News](https://thehackernews.com/2026/05/ollama-out-of-bounds-read-vulnerability.html)
- CVE-2026-5757: unauthenticated remote heap memory disclosure in Ollama's GGUF quantisation engine, version 0.13.5 and earlier (third-party source citing CERT/CC VU#518910) — [IONIX](https://www.ionix.io/threat-center/cve-2026-5757/)
- Mondoo reports three Ollama CVEs in 2026 including Windows updater flaws (page could not be fetched; details unverified) — [Mondoo](https://mondoo.com/blog/three-ollama-cves-bleeding-llama-and-windows-updater-flaws)
- Exposure: about 175,000 hosts with port 11434 publicly reachable and unauthenticated (Jan 2026 scan); about 300,000 vulnerable at CVE publication; Cloud Security Alliance (30 Nov 2026) documents third parties occupying exposed self-hosted model servers — [CSA research note](https://labs.cloudsecurityalliance.org/research/csa-research-note-exposed-ollama-third-party-occupation-2026/); [NYU Shanghai RITS summary](https://rits.shanghai.nyu.edu/ai/bleeding-llama-critical-unauthenticated-memory-leak-hits-300000-ollama-servers/)
- Ollama binds to localhost by default; exposure comes from setting OLLAMA_HOST to a network address. Mitigations: bind 127.0.0.1, firewall 11434, authenticated reverse proxy if remote access needed — [UpGuard](https://www.upguard.com/blog/understanding-and-securing-exposed-ollama-instances.md)
- Ollama Cloud exists, and its docs note Cloud does not support structured outputs — i.e., Ollama now has cloud models alongside local ones — [Ollama docs](https://docs.ollama.com/capabilities/structured-outputs)

### Inferences
- App rules: (1) only connect to 127.0.0.1/localhost, refuse any non-loopback endpoint unless the user explicitly sets one; (2) check and display the runtime version, warn if below a known-fixed version; (3) never call /api/create or pull models automatically; let the user install models; pin model names that are known local models, not "-cloud" variants, so text cannot silently go to a hosted model; (4) log nothing of the prompt text outside the app's own storage; (5) any localhost HTTP service can be reached by other local processes and by malicious web pages via DNS-rebinding or CSRF-style attacks, so prefer a runtime with origin checks or an embedded engine (llama.cpp linked as a library or a child process on a random port) in a later phase.
- Model provenance: download only from the original publisher's Hugging Face org or the Ollama library's official tags; GGUF parser bugs above show that a malicious model file is a code-execution-adjacent risk.
- Corporate policy on confidential and privileged material governs regardless of "local"; the feature should be opt-in and clearly labelled as running on this computer.

### Gaps
- Ollama telemetry behaviour (whether the desktop app or update checker sends usage data) was not established from a primary source in this session.
- LM Studio's telemetry and network behaviour not researched.
