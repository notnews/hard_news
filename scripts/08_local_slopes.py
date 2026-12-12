# /// script
# requires-python = ">=3.12"
# dependencies = ["incline==2.0.0"]
# ///
"""Plot the rate of change in each annual airtime share at three time scales."""

from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
from incline import Given, LocalPolynomial, SiZer  # noqa: E402

ROOT = Path(__file__).resolve().parents[1]
BANDWIDTHS = np.array([3, 6, 9])
COLORS = ["#708093", "#007A86", "#AA522E"]
PANELS = {
    "d2_nonpolitical": "Concerns public affairs",
    "d4_nosocietal": "Explains broader social conditions or consequences",
}


def main():
    annual = pd.read_csv(ROOT / "data/derived/annual_airtime.csv")
    fig, axes = plt.subplots(
        2, 1, sharex=True, sharey=True, figsize=(7, 4.8), layout="constrained"
    )
    for ax, (measure, title) in zip(axes, PANELS.items(), strict=True):
        data = annual.loc[annual.definition == measure].sort_values("year")
        years = data.year.to_numpy()
        # The sample was drawn independently within calendar years.
        noise = Given(np.diag((100 * data.se.to_numpy()) ** 2))
        model = SiZer(
            smoother=LocalPolynomial(degree=1),
            scales=BANDWIDTHS / np.ptp(years),
            noise=noise,
            simultaneous=True,
            random_state=2718,
        )
        fit = model.fit(
            data.assign(points=100 * data.share),
            time_column="year",
            value_column="points",
        )
        ax.axhline(0, color="black", linewidth=0.7)
        for width, color, slope, flag in zip(
            BANDWIDTHS, COLORS, fit.derivative, fit.significance, strict=True
        ):
            ax.plot(years, slope, color=color, label=f"{width} years")
            marked = flag != 0
            ax.scatter(years[marked], slope[marked], color=color, s=8)
        ax.set_title(title, fontsize=11)
        ax.spines[["top", "right"]].set_visible(False)
        ax.grid(axis="y", alpha=0.17)
    axes[0].legend(loc="upper right", ncol=3, frameon=False, fontsize=9)
    fig.supylabel("Local change (percentage points per year)", fontsize=10)
    fig.savefig(ROOT / "figs/local_slopes.pdf")
    fig.savefig(ROOT / "figs/local_slopes.png", dpi=180)
    plt.close(fig)


if __name__ == "__main__":
    main()
