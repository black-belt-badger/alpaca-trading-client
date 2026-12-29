"""Check both Haddocks and prepare the private Hackage-format copy."""
from pathlib import Path
import re
import sys

bundle, stack = map(Path, sys.argv[1:])
example, = re.findall(r"^```haskell\n(.*?)^```$", Path("GUIDE.md").read_text(), re.M | re.S)
if example not in Path("examples/offline-consumer/app/Main.hs").read_text():
    sys.exit("guide example differs from installed caller")
page = "Alpaca-Trading-Paper.html"
api = "Alpaca-Trading-Read.html"
types = "PaperCredentials PaperError CredentialError".split()
values = """paperCredentials readPaper InvalidCredentials RejectedRequest SetupFailed
TransportFailed TimedOut InvalidResponse UnsupportedEncoding BodyTooLarge""".split()
expected = {"t:" + name for name in types} | {"v:" + name for name in values}


def check(directory, api_dir):
    html = (directory / page).read_text()
    hoogle = (directory / "alpaca-trading-client.txt").read_text()
    if set(re.findall(r'id="([tv]:[^"]+)"', html)) != expected:
        sys.exit(f"unexpected public surface in {directory}")
    for name in types + values:
        if not re.search(rf"^(?:data {name}$|{name} :: )", hoogle, re.M):
            sys.exit(f"missing Hoogle export {name}")
    for name in ["TradingRead", "Outcome"]:
        if (f'{api}#t:{name}"' not in html or
                f'id="t:{name}"' not in (api_dir / api).read_text()):
            sys.exit(f"missing API link {name}")
    for asset in ["linuwial.css", "quick-jump.css", "haddock-bundle.min.js", "doc-index.html"]:
        if asset not in html or not (directory / asset).is_file():
            sys.exit(f"missing asset {asset}")


check(stack, stack.parent / "alpaca-trading-api-0.1.0.0")
check(bundle, Path("../alpaca-trading-api/dist/doc/html/alpaca-trading-api"))

# Cabal generates this unreferenced module with absolute installation
# paths. It is not part of the authored sources or the public interface.
(bundle / "src/Paths_alpaca_trading_client.html").unlink(missing_ok=True)

# Haddock 2.31 links instance definitions to nonexistent hidden-module
# pages and class methods to absent local anchors. Keep the generated
# text, point to the included source and drop only dangling method links.
html = (bundle / page).read_text()
for module in ("Engine", "Response"):
    html = html.replace(f'href="Alpaca-Trading-Paper-{module}.html"',
                        f'href="src/Alpaca.Trading.Paper.{module}.html"')
for name in ("show", "showsPrec", "showList", "-61--61-", "-47--61-",
             "toException", "fromException", "displayException", "backtraceDesired"):
    if f'id="v:{name}"' not in html:
        html = re.sub(rf'<a href="#v:{name}" class="selflink">#</a>', '', html)
        html = re.sub(rf'<a href="#v:{name}">([^<]+)</a>', r'\1', html)
(bundle / page).write_text(html)
for file in (bundle / page, bundle / "doc-index.html"):
    for ref in re.findall(r'(?:href|src)="([^"]+)"', file.read_text()):
        if ref.startswith(("/", "http:", "https:")):
            continue
        path, _, anchor = ref.partition("#")
        target = bundle / path if path else file
        if not target.is_file() or (anchor and f'id="{anchor}"' not in target.read_text()):
            sys.exit(f"missing local documentation target {ref}")
print("PASS HTML exports, Hoogle, API references and local documentation links")
