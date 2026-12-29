#!/usr/bin/env python3
"""Record the animations of the README: the real Lem, in tmux.

    python3 demo/record.py [--lem lem] [--out demo/out] [--only browse,copy,tree]

Needs tmux, ffmpeg, git, Pillow and JetBrains Mono. It uses its own configuration of
Lem and a project in /tmp/lem-dirvish-<scene>, which it creates and deletes.
"""
import argparse, os, re, shutil, subprocess, sys, tempfile, threading, time
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

ROOT = Path(__file__).resolve().parent.parent
COLS, ROWS, FPS, SIZE = 104, 24, 10, 18
FONTS = ["/usr/share/fonts/TTF/JetBrainsMono-%s.ttf", "/usr/share/fonts/truetype/jetbrains-mono/JetBrainsMono-%s.ttf"]
THEMES = {
    "dark": dict(lem="emacs-dark", bg=(28, 28, 28), fg=(214, 218, 226), bar=(44, 44, 46), key=(244, 200, 108)),
    "light": dict(lem="emacs-light", bg=(255, 255, 255), fg=(36, 41, 51), bar=(234, 236, 240), key=(150, 90, 0)),
}
CART = """from money import money


def total(prices):
    result = 0
    for price in prices:
        result += price
    return result


def receipt(prices):
    lines = [money(price) for price in prices]
    lines.append("Total " + money(total(prices)))
    return lines


def discount(prices, percent):
    return total(prices) * (100 - percent) // 100
"""
FILES = {
    "README.md": "# Shop\n\nA small shop, to show the editor.\n",
    "src/cart.py": CART,
    "src/money.py": "def money(cents):\n    return f'${cents / 100:.2f}'\n",
    "src/api/orders.py": "from cart import total\n\n\ndef order(prices):\n    return {'total': total(prices)}\n",
    "tests/test_cart.py": "from cart import total\n\n\ndef test_total():\n    assert total([2, 3]) == 5\n",
    "docs/notes.md": "Notes\n",
}


def make_project(project):
    for name, text in FILES.items():
        (project / name).parent.mkdir(parents=True, exist_ok=True)
        (project / name).write_text(text)
    git = ["git", "-C", str(project), "-c", "user.name=Demo", "-c", "user.email=demo@example.com"]
    environment = {**os.environ, "GIT_CONFIG_GLOBAL": "/dev/null", "GIT_CONFIG_SYSTEM": "/dev/null"}
    for command in (["init", "-q", "-b", "main"], ["add", "."], ["commit", "-qm", "Open the shop"]):
        subprocess.run([*git, *command], check=True, env=environment)
    with open(project / "src/money.py", "a") as file:
        file.write("\n\ndef free(cents):\n    return cents == 0\n")


# A step is ("say", caption), ("keys", key...), ("type", text), ("wait", seconds)
# or ("until", text on the screen).
SCENES = {
    "browse": [
        ("say", "C-x d: open the folder of this file"),
        ("wait", 1),
        ("keys", "C-x", "d"),
        ("until", "Dirvish"),
        ("wait", 1.8),
        ("say", "Move, and see each file at the right"),
        ("keys", "C-n"),
        ("wait", 1.4),
        ("keys", "C-n"),
        ("wait", 1.4),
        ("say", "^ goes up, Tab unfolds a folder"),
        ("keys", "^"),
        ("wait", 1.6),
        ("keys", "Tab"),
        ("wait", 1.8),
        ("say", "/ shows only the names with some words"),
        ("keys", "/"),
        ("wait", 0.6),
        ("type", "read"),
        ("wait", 0.4),
        ("keys", "Enter"),
        ("wait", 1.8),
        ("say", "q closes it. Your windows come back"),
        ("keys", "q"),
        ("wait", 2.2)],
    "copy": [
        ("say", "m marks files"),
        ("wait", 0.6),
        ("keys", "C-x", "d"),
        ("until", "Dirvish"),
        ("wait", 1.2),
        ("keys", "m"),
        ("wait", 0.9),
        ("keys", "m"),
        ("wait", 1.4),
        ("say", "Go to another folder"),
        ("keys", "^"),
        ("wait", 1.2),
        ("keys", "M-<"),
        ("keys", "C-n"),
        ("wait", 1),
        ("keys", "Enter"),
        ("wait", 1.4),
        ("say", "y y copies them here"),
        ("keys", "y", "y"),
        ("wait", 3.2),
        ("keys", "q"),
        ("wait", 1)],
    "tree": [
        ("say", "C-x C-d: the tree of the project"),
        ("wait", 0.8),
        ("keys", "C-x", "C-d"),
        ("wait", 2),
        ("say", "It follows the file that you edit"),
        ("keys", "C-x", "C-f"),
        ("wait", 0.7),
        ("keys", "C-a", "C-k"),
        ("type", "/tmp/lem-dirvish-tree/shop/src/api/orders.py"),
        ("wait", 0.5),
        ("keys", "Enter"),
        ("wait", 2.4),
        ("say", "C-x C-d goes to it, and again closes it"),
        ("keys", "C-x", "C-d"),
        ("wait", 1.4),
        ("keys", "C-x", "C-d"),
        ("wait", 2)],
}

def font(kind):
    for path in FONTS:
        if os.path.exists(path % kind):
            return ImageFont.truetype(path % kind, SIZE)
    sys.exit("JetBrains Mono was not found")


REGULAR, BOLD = font("Regular"), font("Bold")
CW, LH, PAD, BAR = REGULAR.getlength("M"), SIZE + 7, 16, 40
WIDTH, HEIGHT = int(COLS * CW) + 2 * PAD, ROWS * LH + 2 * PAD + BAR


def xterm(n):
    base = [(0, 0, 0), (205, 0, 0), (0, 205, 0), (205, 205, 0), (0, 0, 238), (205, 0, 205), (0, 205, 205),
            (229, 229, 229), (127, 127, 127), (255, 0, 0), (0, 255, 0), (255, 255, 0), (92, 92, 255),
            (255, 0, 255), (0, 255, 255), (255, 255, 255)]
    if n < 16:
        return base[n]
    if n >= 232:
        return (8 + 10 * (n - 232),) * 3
    n -= 16
    return tuple(0 if v == 0 else 55 + 40 * v for v in (n // 36, n // 6 % 6, n % 6))


def cells(line):
    """Yield (character, foreground, background, bold, underline) from a line of capture-pane -e."""
    fg = bg = None
    bold = under = reverse = False
    for sgr, char in re.findall(r"\x1b\[([\d;:]*)m|(.)", re.sub(r"\x1b(\(B|\][^\x07\x1b]*(\x07|\x1b\\))", "", line)):
        if char:
            yield char, bg if reverse else fg, fg if reverse else bg, bold, under, reverse
            continue
        codes = [int(c or 0) for c in re.split("[;:]", sgr)]
        while codes:
            c = codes.pop(0)
            if c == 0:
                fg = bg = None
                bold = under = reverse = False
            elif c == 1: bold = True
            elif c == 22: bold = False
            elif c == 4: under = True
            elif c == 24: under = False
            elif c == 7: reverse = True
            elif c == 27: reverse = False
            elif c in (38, 48):
                kind = codes.pop(0)
                color = xterm(codes.pop(0)) if kind == 5 else tuple(codes.pop(0) for _ in range(3))
                if c == 38: fg = color
                else: bg = color
            elif c == 39: fg = None
            elif c == 49: bg = None
            elif 30 <= c <= 37: fg = xterm(c - 30)
            elif 40 <= c <= 47: bg = xterm(c - 40)
            elif 90 <= c <= 97: fg = xterm(c - 82)
            elif 100 <= c <= 107: bg = xterm(c - 92)


def draw(screen, cursor, caption, theme):
    t = THEMES[theme]
    image = Image.new("RGB", (WIDTH, HEIGHT), t["bg"])
    d = ImageDraw.Draw(image)
    d.rectangle([0, 0, WIDTH, BAR], fill=t["bar"])
    for i, color in enumerate([(255, 95, 86), (255, 189, 46), (39, 201, 63)]):
        d.ellipse([PAD + i * 24, 13, PAD + i * 24 + 13, 26], fill=color)
    d.text(((WIDTH - BOLD.getlength(caption)) / 2 + 30, 8), caption, font=BOLD, fill=t["key"])
    for row, line in enumerate(screen[:ROWS]):
        y = BAR + PAD + row * LH
        for column, (char, fg, bg, bold, under, reverse) in enumerate(cells(line)):
            x = PAD + column * CW
            here = cursor == (column, row)
            fg, bg = fg or (t["bg"] if reverse else t["fg"]), bg or (t["fg"] if reverse else None)
            if here:
                fg, bg = t["bg"], t["fg"]
            if bg:
                d.rectangle([x, y, x + CW, y + LH - 1], fill=bg)
            if char != " ":
                d.text((x, y + 1), char, font=BOLD if bold else REGULAR, fill=fg)
            if under:
                d.line([x, y + LH - 3, x + CW, y + LH - 3], fill=fg)
        if cursor[1] == row and cursor[0] >= len(list(cells(line))):
            x = PAD + cursor[0] * CW
            d.rectangle([x, y, x + CW, y + LH - 1], fill=t["fg"])
    return image


def record(scene, theme, lem, out):
    work = Path(tempfile.mkdtemp(prefix="lem-dirvish-demo-"))
    (work / "init.lisp").write_text(f'''(asdf:load-asd #p"{ROOT}/lem-dirvish.asd")
(asdf:load-system :lem-dirvish)
(setf lem-dirvish:*icons* nil) ; the font of the pictures has no icons
(define-key *global-keymap* "C-x d" 'lem-dirvish:dirvish)
(define-key *global-keymap* "C-x C-d" 'lem-dirvish:dirvish-side)
(load-theme "{THEMES[theme]['lem']}")
''')
    (work / "tmux.conf").write_text("set -g status off\nset -g default-terminal xterm-256color\n")
    project = Path(f"/tmp/lem-dirvish-{scene}/shop")
    shutil.rmtree(project.parent, ignore_errors=True)
    make_project(project)
    tmux = ["tmux", "-L", f"lem-dirvish-{scene}-{theme}", "-f", str(work / "tmux.conf")]

    def run(*args):
        return subprocess.run([*tmux, *args], capture_output=True, text=True, check=True).stdout

    frames, state = [], {"caption": "lem-dirvish", "on": False, "done": False}

    def watch():
        due = time.monotonic()
        while not state["done"]:
            if state["on"]:
                screen = run("capture-pane", "-p", "-e", "-N").split("\n")
                x, y = map(int, run("display-message", "-p", "#{cursor_x} #{cursor_y}").split())
                frames.append((screen, (x, y), state["caption"]))
            due += 1 / FPS
            time.sleep(max(0, due - time.monotonic()))

    def until(text, seconds=25):
        end = time.monotonic() + seconds
        while text not in run("capture-pane", "-p"):
            if time.monotonic() > end:
                raise SystemExit(f"{scene}: {text!r} never appeared:\n" + run("capture-pane", "-p"))
            time.sleep(.05)

    environment = {**os.environ, "LEM_HOME": f"{work}/", "COLORTERM": "truecolor"}
    try:
        subprocess.run([*tmux, "new-session", "-d", "-x", str(COLS), "-y", str(ROWS), "-c", str(project),
                        f"{lem} -i ncurses src/cart.py"], env=environment, check=True)
        run("resize-window", "-x", str(COLS), "-y", str(ROWS))
        until("def total")
        time.sleep(2)
        watcher = threading.Thread(target=watch)
        watcher.start()
        state["on"] = True
        try:
            for kind, *rest in SCENES[scene]:
                if kind == "say": state["caption"] = rest[0]
                elif kind == "keys": run("send-keys", *rest)
                elif kind == "wait": time.sleep(rest[0])
                elif kind == "until": until(rest[0])
                elif kind == "type":
                    for char in rest[0]:
                        run("send-keys", "-l", char)
                        time.sleep(.045)
        finally:
            state["done"] = True
            watcher.join()
    finally:
        subprocess.run([*tmux, "kill-server"], capture_output=True)
        shutil.rmtree(work, ignore_errors=True)
        shutil.rmtree(project.parent, ignore_errors=True)

    pictures = Path(tempfile.mkdtemp(prefix="lem-dirvish-frames-"))
    previous = image = None
    for i, frame in enumerate(frames):
        if frame != previous:
            image, previous = draw(*frame, theme), frame
        image.save(pictures / f"{i:05d}.png", compress_level=1)
    image.save(out / f"{scene}-{theme}.png")
    gif = out / f"{scene}-{theme}.gif"
    subprocess.run(["ffmpeg", "-y", "-loglevel", "error", "-framerate", str(FPS), "-i", str(pictures / "%05d.png"),
                    "-vf", "split[a][b];[a]palettegen=max_colors=96:stats_mode=diff[p];[b][p]paletteuse=dither=none:diff_mode=rectangle",
                    str(gif)], check=True)
    shutil.rmtree(pictures)
    print(f"{gif.name}: {len(frames) / FPS:.0f} s, {gif.stat().st_size // 1024} KiB", flush=True)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--lem", default="lem")
    parser.add_argument("--out", default=ROOT / "demo/out", type=Path)
    parser.add_argument("--only", default=",".join(SCENES))
    parser.add_argument("--themes", default="dark")
    options = parser.parse_args()
    options.out.mkdir(parents=True, exist_ok=True)
    for scene in options.only.split(","):
        for theme in options.themes.split(","):
            record(scene, theme, options.lem, options.out)


main()
