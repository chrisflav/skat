"""Browser test of the play page: plays whole games in Chrome through the page itself.

    pip install playwright==1.66.1
    python test_page.py BUNDLE_DIR [--require-net] [--page game.html]

Serves BUNDLE_DIR (the output of build.sh / web/build.py) on localhost and drives the
installed Google Chrome (Playwright channel "chrome", no browser download): a game with the
setup heuristic in German, a game as declarer with own trumps and discard in English, every
bot as an opponent, the score sheet and replaying a deal from its link. Fails on any page
error, console error or failed request (except /favicon.ico) and, for a built bundle, if a
file is loaded without the bundle's version. With --require-net the network bot (stammtisch)
must be offered.
"""

import argparse
import functools
import http.server
import sys
import threading
import time

from playwright.sync_api import sync_playwright

LEGAL = ".sp-bottom button.sp-slot.sp-legal:not([disabled])"


class Handler(http.server.SimpleHTTPRequestHandler):
    extensions_map = {**http.server.SimpleHTTPRequestHandler.extensions_map,
                      ".wasm": "application/wasm", ".js": "text/javascript"}

    def log_message(self, *args):
        pass


def serve(directory):
    httpd = http.server.ThreadingHTTPServer(("127.0.0.1", 0), functools.partial(Handler, directory=directory))
    threading.Thread(target=httpd.serve_forever, daemon=True).start()
    return httpd, f"http://127.0.0.1:{httpd.server_address[1]}/"


def check(cond, what):
    if not cond:
        sys.exit(f"FAIL: {what}")
    print(f"ok: {what}")


def play_to_end(page, limit=180):
    """Plays the first legal card whenever it is the human's turn, until the game is over."""
    t0 = time.time()
    while not page.locator(".sp-result").count():
        if time.time() - t0 > limit:
            sys.exit("FAIL: the game did not finish")
        btn = page.locator(LEGAL)
        if btn.count():
            try:
                btn.first.click(timeout=3000)
            except Exception:
                continue  # the page moved on under the click (a trick or the game ended)
        else:
            page.wait_for_timeout(50)


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("bundle")
    ap.add_argument("--require-net", action="store_true")
    ap.add_argument("--channel", default="chrome", help="Playwright browser channel")
    ap.add_argument("--page", default="", help="page under BUNDLE_DIR (e.g. game.html of a built site)")
    a = ap.parse_args()
    httpd, url = serve(a.bundle)
    url += a.page
    errors = []
    with sync_playwright() as p:
        browser = p.chromium.launch(channel=a.channel, headless=True)
        page = browser.new_page(viewport={"width": 1200, "height": 900}, locale="de-DE")
        page.on("pageerror", lambda e: errors.append(f"page error: {e}"))
        # failed loads are reported by URL below (the console message has none)
        page.on("console", lambda m: m.type == "error" and not m.text.startswith("Failed to load resource")
                and errors.append(f"console: {m.text}"))
        # the leaderboard's pages have no favicon: the browser's request for it may fail
        page.on("response", lambda r: r.status >= 400 and not r.url.endswith("/favicon.ico")
                and errors.append(f"HTTP {r.status}: {r.url}"))
        page.on("requestfailed", lambda r: errors.append(f"request failed: {r.url}"))
        requests = []
        page.on("request", lambda r: requests.append(r.url))

        # 1. German (from the browser), the heuristic's setup, Forehand
        page.goto(url + "#seed=12345&seat=0")
        page.wait_for_selector(".sp-panel .sp-hand", timeout=30000)
        check(page.locator(".sp-panel .sp-hand .sp-slot").count() == 10, "ten cards dealt")
        check("Vorschlag" in page.locator(".sp-proposal").inner_text(), "German texts, a proposal")
        names = page.locator(".sp-toolbar select").first.locator("option:not([disabled])").all_inner_texts()
        check({"house", "faustregel", "random"} <= set(names), f"bots offered: {names}")
        if a.require_net:
            check("stammtisch" in names, "the network bot is offered")
        page.locator(".sp-toolbar select").nth(2).select_option("fast")
        page.locator(".sp-panel button.sp-primary").click()
        play_to_end(page)
        check(page.locator(".sp-bottom .sp-slot").count() == 0, "all cards played")
        text = page.locator(".sp-result").inner_text()
        check("Spielwert" in text and "Seeger-Fabian" in text, "German result with value and score")
        check(page.locator(".sp-reveal-row").count() == 5, "all hands, the Skat and the discard shown")

        # 2. English, other opponents, declaring with own trumps and discard
        page.locator(".sp-lang button", has_text="EN").click()
        check(page.locator(".sp-toolbar button.sp-primary").inner_text() == "New game", "switched to English")
        page.locator(".sp-toolbar select").nth(0).select_option("faustregel")
        page.locator(".sp-toolbar select").nth(1).select_option("random")
        page.locator(".sp-result button.sp-primary").click()
        page.wait_for_selector(".sp-panel .sp-hand")
        if page.locator("button", has_text="Declare myself").count():
            page.locator("button", has_text="Declare myself").click()
        page.wait_for_selector(".sp-games")
        page.locator(".sp-game", has_text="Spades").click()
        page.wait_for_function("document.querySelector('.sp-game.sp-on')?.textContent.includes('Spades')")
        check(page.locator(".sp-panel .sp-slot").count() == 12, "twelve cards after the pickup")
        check(page.locator(".sp-panel .sp-chosen").count() == 2, "two cards suggested for the discard")
        page.locator(".sp-panel button.sp-primary", has_text="Start").click()
        page.wait_for_selector(".sp-info")
        check("You play" in page.locator(".sp-contract").inner_text(), "the human declares")
        check(page.locator(".sp-info .sp-mini-row").first.locator("img").count() == 2, "own discard visible")
        play_to_end(page)
        check("Game value" in page.locator(".sp-result").inner_text(), "English result")
        check(page.locator(".sp-sheet tbody tr").count() == 3, "two games and the total on the score sheet")

        # 3. the house agent (and stammtisch, if there) on a replayed deal, a hint
        page.locator(".sp-toolbar select").nth(0).select_option("house")
        if "stammtisch" in names:
            page.locator(".sp-toolbar select").nth(1).select_option("stammtisch")
        page.goto(url + "#seed=777&seat=2")
        page.wait_for_selector(".sp-panel .sp-hand")
        check("Rearhand" in page.locator(".sp-seatline").inner_text(), "replayed deal in the given seat")
        if page.locator("button", has_text="Play it").count():
            page.locator("button", has_text="Play it").click()
        else:
            page.locator(".sp-panel button.sp-primary").click()
        page.wait_for_selector(LEGAL, timeout=60000)
        page.locator(".sp-mebar button", has_text="Hint").click()
        page.wait_for_selector(".sp-hinted", timeout=30000)
        check(True, "a hint marks a card")
        play_to_end(page)

        browser.close()
    httpd.shutdown()

    # with a versioned play.js (built bundle), every file of the bundle carries the version
    from urllib.parse import parse_qs, urlparse
    def v_of(u):
        return parse_qs(urlparse(u).query).get("v", [None])[0]
    script = [u for u in requests if urlparse(u).path.endswith("/play.js")]
    version = v_of(script[0]) if script else None
    if version:
        files = [u for u in requests if urlparse(u).path.endswith((".wasm", ".bin", "worker.js", ".svg"))]
        check(files and all(v_of(u) == version for u in files),
              f"every bundle file loaded with version {version} ({len(files)} requests)")
    check(not errors, f"no page or console errors {errors}")


if __name__ == "__main__":
    main()
