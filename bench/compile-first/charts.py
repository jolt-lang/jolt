"""Rebuild the GitHub figures from the recorded logs with Python 3 and librsvg."""
import csv
import re
import statistics
import subprocess
from html import escape
from pathlib import Path

ROOT = Path(__file__).resolve().parent
INK, MUTED, GRID = "#172b42", "#485e75", "#dae3ee"
CURRENT, COMPILED, MEMO, ONE = "#078678", "#346ada", "#cb7514", "#7763bd"


def value(log, pattern):
    text = (ROOT / (log + ".log")).read_text()
    return float(re.search(pattern, text, re.MULTILINE).group(1))


class Figure:
    def __init__(self, height, title, caption):
        self.parts = [
            f'<svg xmlns="http://www.w3.org/2000/svg" width="760" height="{height}" '
            'font-family="Helvetica Neue,Arial,sans-serif">',
            '<rect width="100%" height="100%" fill="#ffffff"/>',
        ]
        self.text(24, 37, title, 23, bold=True)
        self.text(24, 62, caption, 15, MUTED)

    def text(self, x, y, label, size=15, color=INK, bold=False, anchor="start"):
        self.parts.append(
            f'<text x="{x}" y="{y}" font-size="{size}" fill="{color}" '
            f'font-weight="{700 if bold else 400}" text-anchor="{anchor}">'
            f'{escape(label)}</text>'
        )

    def rect(self, x, y, w, h, color, radius=0):
        self.parts.append(
            f'<rect x="{x}" y="{y}" width="{w}" height="{h}" '
            f'rx="{radius}" fill="{color}"/>'
        )

    def axis(self, ticks, top, bottom, unit, start=0):
        self.scale = 488 / (ticks[-1] - start)
        for tick in ticks:
            x = 177 + (tick - start) * self.scale
            self.rect(x, top, 1, bottom - top, GRID)
            self.text(x, bottom + 20, f"{tick} {unit}", 13, MUTED, anchor="middle")

    def bar(self, y, n, color, label, height):
        w = n * self.scale
        self.rect(177, y - height / 2, w, height, color, 3)
        self.text(186 + w, y + 5, label, 15, bold=True)

    def save(self, name):
        svg = "".join(self.parts) + "</svg>"
        self.render(name, svg)
        for light, dark in zip(
            ["#ffffff", INK, MUTED, GRID, CURRENT, COMPILED, MEMO, ONE],
            ["#0d1117", "#f0f6fc", "#b1bfd0", "#303a47", "#41c7b6", "#709eff", "#efac53", "#ae94f9"],
        ):
            svg = svg.replace(light, dark)
        self.render(name + "-dark", svg)

    @staticmethod
    def render(name, svg):
        subprocess.run(
            ["rsvg-convert", "-z", "2", "-o", ROOT / (name + ".png")],
            input=svg.encode(), check=True,
        )


def script():
    fig = Figure(263, "Cold jolt script · time to first result",
                 "clj200k  /  Each dot is a fresh process with an empty Jolt cache. Lines mark medians.")
    with (ROOT / "script-cold.csv").open() as f:
        rows = list(csv.DictReader(f))
    fig.axis([1.6, 1.8, 2.0, 2.2, 2.4], 84, 182, "s", start=1.6)
    for i, (key, label, color) in enumerate([("baseline", "#2305", CURRENT),
                                              ("lean", "Prototype", COMPILED)]):
        times = [float(r["first_result_s"]) for r in rows if r["binary"] == key]
        assert len(times) == 8
        y = 106 + 54 * i
        fig.text(24, y + 5, label, 16, bold=True)
        fig.rect(177, y, 488, 1, GRID)
        lanes = [-100, -100, -100, -100]
        for t in sorted(times):
            x = 177 + (t - 1.6) * fig.scale
            j = next(j for j, prev in enumerate(lanes) if x - prev > 11)
            lanes[j] = x
            fig.rect(x - 5, y + [0, -12, 12, -23][j] - 5, 10, 10, color, 5)
        med = statistics.median(times)
        fig.rect(177 + (med - 1.6) * fig.scale - 1.5, y - 19, 3, 38, INK, 1)
        fig.text(736, y + 5, f"{med:.2f} s", 16, bold=True, anchor="end")
    fig.text(24, 240, "Eight alternating pairs · Same checksum in all 16 runs · No compiled namespace files written", 15, MUTED)
    fig.save("script-cold")


def launch():
    fig = Figure(303, "Cold jolt run · first launch with an empty cache",
                 "clj200k  /  Wall time for one process, including two workload calls")
    fig.axis([0, 15, 30, 45, 60], 86, 222, "s")
    rows = [("Current", "base", "baseline", CURRENT),
            ("One stage", "one", "once", ONE),
            ("Compile-first", "confirm", "narrow", COMPILED)]
    for i, (label, log, key, color) in enumerate(rows):
        n = value(log, rf"^{key} cold\n(?:[^\n]*\n)*?real ([\d.]+)")
        y = 107 + i * 46
        fig.text(24, y + 5, label, 16, bold=True)
        fig.bar(y, n, color, f"{n:.2f} s", 26)
    fig.text(24, 278, "Only compile-first finished caching by first exit. Bars exclude later runs and worker time.", 15, MUTED)
    fig.save("first-launch")


def watch():
    fig = Figure(420, "Time from edit to updated output",
                 "jolt watch  /  Median of 7–8 edits, including the 20 ms polling interval")
    for x, label, color in [(24, "Current", CURRENT), (153, "Compile-first", COMPILED),
                            (326, "Compile-first + memory cache", MEMO)]:
        fig.rect(x, 85, 13, 13, color, 3)
        fig.text(x + 20, 97, label)
    fig.axis([0, 100, 200, 300, 400], 118, 340, "ms")
    for i, label in enumerate(["40 functions", "400 functions", "Shared macro"]):
        center = 150 + 79 * i
        fig.text(24, center + 5, label, 16, bold=True)
        for j, (key, color) in enumerate([("baseline", CURRENT), ("lean", COMPILED), ("memo", MEMO)]):
            if i == 2:
                n = value("graph", rf"^{key} .*median edit ([\d.]+)")
            else:
                n = value("bench-lean", rf"^{key} watch-{[40, 400][i]} 7 ([\d.]+)")
            fig.bar(center + (j - 1) * 21, n, color, f"{n:.0f} ms", 15)
    fig.text(24, 396, "The shared macro affects 10 namespaces with 40 functions each. Lower is faster.", 15, MUTED)
    fig.save("watch-edits")


if __name__ == "__main__":
    script()
    launch()
    watch()
