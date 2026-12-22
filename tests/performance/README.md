# Performance Testing Suite

Automated performance testing and optimization tools for aesthetic.computer.

## Runtime profiling

Use Node 24 with the repository dependencies installed. Check which bytes Chrome can receive before comparing runs. The edge probe requests public static files with and without a same-origin `Origin` header. It leaves the URLs unchanged, executes no site code and never joins Rax. It exits nonzero if a response differs from the AC revision or if that revision changes during the check.

```bash
git fetch origin main
snapshot=$(mktemp -d)
node tests/performance/runtime-edge.mjs > "$snapshot/edge.json"
node tests/performance/runtime-edge.mjs --laklok > "$snapshot/laklok-edge.json"
node --test tests/performance/runtime-*.test.mjs
```

The Lær Klokken check reads the revision from `laklok.com` and checks its runtime and room files without joining chat. Compare `colo`, `cache`, `policy` and `encoding` across runs. A matching build can still be uncached. A hit in one location only confirms reuse there.

To compare static import graphs against a deployed commit, read an archive so local edits stay out of the measurement.

```bash
revision=$(node -p 'require(process.argv[1]).revision' "$snapshot/edge.json")
git archive "$revision" 'rax/*.mjs' 'system/public/aesthetic.computer/*.mjs' \
  'system/public/aesthetic.computer/lib/*.js' 'system/public/aesthetic.computer/dep/*.js' \
  system/public/ac-radio/stream.mjs 'xbox/live/*.mjs' aesel/src/account-access.mjs \
  system/public/aesthetic.computer/lib/disk-worker-manifest.json \
  ':(exclude)system/public/aesthetic.computer/lib/disk.worker.*.mjs' | tar -xf - -C "$snapshot"
node tests/performance/runtime-size.mjs "$snapshot" > "$snapshot/sizes.json"
```

Use `.` instead of the snapshot to measure a working tree. An optional second path writes experimental minified bundles to a fresh directory. Check the exit code before using partial results. `graphs.disk.matched.identical` checks both tree-shaken builds against the worker manifest. `graphs.disk.matched.variant` identifies the matching build. The six graphs overlap and leave dynamic imports external. Compare `min` with `minShaken` for the effect of tree shaking at fixed minification. `minFiles` minifies each file independently. All sizes are bytes, with gzip level 6 and Brotli quality 5 for every graph, plus Brotli 11 for the two tree-shaken disk builds.

For browser runs, use an isolated Linux GPU host with Puppeteer and Chrome at `/usr/bin/google-chrome` or `$CHROME`. These commands visit the live sites. **Selecting `rax` joins the public room as a named guest**. Omit the route list for just the prompt and Notepat.

```bash
out=$(mktemp -d)
node tests/performance/runtime-profile.mjs timing "$out" 5 rax prompt notepat
node tests/performance/runtime-profile.mjs cpu "$out" 2 rax prompt notepat
node tests/performance/runtime-profile.mjs coverage "$out" 1 rax prompt notepat
node tests/performance/runtime-summary.mjs "$out" > "$out/summary.json"
```

For a private Rax run, start an isolated Rax server on loopback and set its port with `RAX_LOCAL_PORT=8080 node tests/performance/runtime-profile.mjs timing "$out" 1 rax`. The harness blocks HTTPS and secure WebSockets on that page and reports the local results separately. Use a fresh output directory for each batch.

Timing pairs an empty Chrome profile with a new page in the same browser. Each visit lasts 10 seconds. `ready` marks the Rax server welcome or AC piece paint. `wire` and `js` count completed HTTP response bytes including headers and cache validation. `before` counts responses finished by that milestone. `sockets` counts incoming WebSocket payload bytes separately. Timings are milliseconds except `task` and `script`, which are seconds on the main target. Heap size is a point sample in bytes.

CPU and coverage run separately for 16 seconds. CPU profiles split at 6 seconds and report leading functions as a share of each target's non-idle leaf samples. Coverage reports observed UTF-16 code units. Unvisited branches may be essential for interaction. A late target attachment can miss early requests or worker execution. Check `excluded` and the individual samples before comparing medians.

## Quick Start

```bash
# Run basic performance tests
npm run test:perf

# Run Chrome DevTools automated tests
npm run test:perf:chrome

# Run full Lighthouse audit (slower, more comprehensive)
npm run test:perf:lighthouse
```

## What Gets Tested

### 1. Boot Performance (`boot-performance.test.mjs`)
- Boot sequence timing
- BIOS load time
- Disk load time
- Typeface loading optimization (on-demand vs preload)

### 2. Chrome DevTools Tests (`chrome-devtools-test.mjs`)
- **Navigation Timing**: DNS, TCP, TTFB, download
- **Paint Metrics**: First Paint, First Contentful Paint
- **Resource Analysis**: Top 10 slowest resources
- **JavaScript Coverage**: Unused code detection
- **DOM Metrics**: Interactive, Complete timing

### 3. Lighthouse Audit (optional)
- Performance score (0-100)
- Core Web Vitals (FCP, LCP, TBT, CLS)
- Speed Index
- Detailed recommendations

## Performance Targets

| Metric | Target | Critical |
|--------|--------|----------|
| Total Boot Time | < 2s | < 5s |
| First Contentful Paint | < 1s | < 2s |
| Time to Interactive | < 3s | < 5s |
| JavaScript Coverage | > 60% | > 40% |

## Output

Test results are logged to console and saved to `./reports/`:
- `lighthouse-{timestamp}.json` - Full Lighthouse reports
- Console output shows real-time metrics

## CI/CD Integration

Tests run automatically on:
- Every push to `main`
- All pull requests
- Manual workflow dispatch

See `.github/workflows/performance-tests.yml` for configuration.

## Environment Variables

```bash
# Set test URL (default: https://localhost:8888)
TEST_URL=https://aesthetic.computer npm run test:perf:chrome

# Enable/disable Lighthouse (default: false for chrome test, true for lighthouse test)
RUN_LIGHTHOUSE=true npm run test:perf:chrome
```

## Recent Optimizations

✅ **Typeface Preload Removal** - Saved ~6 seconds on boot
- Changed from preloading Unifont to on-demand loading
- Stub typeface created instantly
- Glyphs load as needed

✅ **Caddy Server Optimization** - Improved dev server response
- HTTP/2 support
- Better compression (zstd + gzip)
- No-cache headers for instant updates

## Adding New Tests

1. Create test file in `tests/performance/`
2. Add npm script to `package.json`
3. Update this README
4. Update `.github/workflows/performance-tests.yml` if needed

## Troubleshooting

**"Connection refused" errors**
- Make sure dev server is running (`npm run site`)
- Check TEST_URL matches your server

**Lighthouse fails**
- Requires stable connection
- May need to disable in CI with `RUN_LIGHTHOUSE=false`

**Coverage seems low**
- Normal for initial load (modules load on-demand)
- Check unused code with DevTools → Coverage tab

## Resources

- [Chrome DevTools Performance](https://developer.chrome.com/docs/devtools/performance/)
- [Lighthouse Documentation](https://developer.chrome.com/docs/lighthouse/)
- [Performance API](https://developer.mozilla.org/en-US/docs/Web/API/Performance)
- [Puppeteer](https://pptr.dev/)
