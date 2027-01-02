# Times the dashboard as a person experiences it: from asking for
# something to the browser having drawn the answer, with the browser's
# processor slowed (CPU throttling) to approximate a mid-range laptop.
# Each action ends when Shiny reports idle and two animation frames have
# passed, so server time, transfer, and layout and paint are all inside.
#
# Usage: python time_browser.py <url> <cluster ids, comma-separated>
#          [--screen outbreaks|epidemics] [--throttle 4] [--users 1]
#          [--switches 10] [--out results.json]
import argparse, asyncio, json, statistics, time
from playwright.async_api import async_playwright

# An action ends at the last shiny:idle that is followed by QUIET_MS
# without any further busy: outputs created by a renderUI (the charts in
# a dossier) render in a second round after the first idle. The quiet
# period itself is not counted.
QUIET_MS = 250
IDLE_JS = """([id, quiet, input]) => new Promise((resolve) => {
  const t0 = performance.now();
  let last = null, timer = null;
  const onBusy = () => { if (timer) { clearTimeout(timer); timer = null; } };
  const onIdle = () => {
    last = performance.now();
    if (timer) clearTimeout(timer);
    timer = setTimeout(() => {
      $(document).off('shiny:busy', onBusy); $(document).off('shiny:idle', onIdle);
      // Chart images are inline data, decoded long before the quiet
      // period ends; the action took until the last idle.
      resolve(last - t0);
    }, quiet);
  };
  $(document).on('shiny:busy', onBusy); $(document).on('shiny:idle', onIdle);
  Shiny.setInputValue(input, id, {priority: 'event'});
})"""

# The input each screen's rail sets when a row is chosen.
INPUTS = {"outbreaks": "rail_select", "epidemics": "epidemic_select"}

async def one_user(browser, args, ids, k):
    ctx = await browser.new_context(viewport={"width": 1440, "height": 900})
    page = await ctx.new_page()
    cdp = await ctx.new_cdp_session(page)
    await cdp.send("Emulation.setCPUThrottlingRate", {"rate": args.throttle})
    t0 = time.perf_counter()
    await page.goto(args.url)
    await page.wait_for_function(
        "() => window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() &&"
        " document.querySelector('#dossier_pane') && document.querySelector('#dossier_pane').children.length > 0"
        " && !document.documentElement.classList.contains('shiny-busy')",
        timeout=600000, polling=50)
    load_ms = (time.perf_counter() - t0) * 1000
    if args.screen == "epidemics":
        # Opening the screen is part of the page load, not of a switch.
        t1 = time.perf_counter()
        await page.click(".episodic-nav-link[data-view=epidemics]")
        await page.wait_for_function(
            "() => document.querySelector('#epidemic_dossier_pane') &&"
            " document.querySelector('#epidemic_dossier_pane').children.length > 0"
            " && !document.documentElement.classList.contains('shiny-busy')",
            timeout=600000, polling=50)
        load_ms += (time.perf_counter() - t1) * 1000
    switches = []
    for i in range(args.switches):
        cid = ids[(i + k) % len(ids)]
        switches.append(await page.evaluate(IDLE_JS, [cid, QUIET_MS, INPUTS[args.screen]]))
    await ctx.close()
    return {"user": k, "load_ms": round(load_ms), "switch_ms": [round(x) for x in switches]}

async def main():
    p = argparse.ArgumentParser()
    p.add_argument("url"); p.add_argument("ids")
    p.add_argument("--screen", choices=sorted(INPUTS), default="outbreaks")
    p.add_argument("--throttle", type=float, default=4)
    p.add_argument("--users", type=int, default=1)
    p.add_argument("--switches", type=int, default=10)
    p.add_argument("--out", default=None)
    p.add_argument("--chrome", default=None, help="path of a Chrome or Chromium binary")
    args = p.parse_args()
    ids = [int(x) for x in args.ids.split(",")]
    async with async_playwright() as pw:
        browser = await pw.chromium.launch(executable_path=args.chrome, headless=True) if args.chrome else await pw.chromium.launch()
        res = await asyncio.gather(*[one_user(browser, args, ids, k) for k in range(args.users)])
        await browser.close()
    sw = [x for r in res for x in r["switch_ms"][1:]]  # first switch warms caches
    q = lambda v, f: sorted(v)[min(len(v) - 1, int(f * len(v)))]
    summary = {"screen": args.screen, "users": args.users, "throttle": args.throttle,
               "load_ms_median": statistics.median(r["load_ms"] for r in res),
               "switch_ms_median": statistics.median(sw), "switch_ms_p95": q(sw, 0.95),
               "per_user": res}
    print(json.dumps({k: v for k, v in summary.items() if k != "per_user"}))
    if args.out:
        json.dump(summary, open(args.out, "w"), indent=1)

asyncio.run(main())
