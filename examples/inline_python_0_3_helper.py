"""Reusable scikit-learn + Matplotlib module loaded at compile time via $(pySource ...)."""

import io
import numpy as np
from sklearn.datasets import make_moons
from sklearn.model_selection import train_test_split
from sklearn.svm import SVC
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt


def fit_and_plot_svm(c_reg=2.0, gamma=1.5, noise=0.22):
    X, y = make_moons(n_samples=260, noise=noise, random_state=42)
    X_tr, X_te, y_tr, y_te = train_test_split(X, y, test_size=0.3, random_state=42)

    clf = SVC(kernel="rbf", C=c_reg, gamma=gamma, probability=True, random_state=42)
    clf.fit(X_tr, y_tr)
    acc = float(clf.score(X_te, y_te))
    n_sv = int(len(clf.support_))

    xx, yy = np.meshgrid(
        np.linspace(X[:, 0].min() - 0.5, X[:, 0].max() + 0.5, 220),
        np.linspace(X[:, 1].min() - 0.5, X[:, 1].max() + 0.5, 220),
    )
    Z = clf.predict_proba(np.c_[xx.ravel(), yy.ravel()])[:, 1].reshape(xx.shape)

    fig, ax = plt.subplots(figsize=(7.6, 4.4), dpi=110)
    fig.patch.set_facecolor("#ffffff")
    cf = ax.contourf(xx, yy, Z, levels=20, cmap="RdBu", alpha=0.78)
    ax.contour(xx, yy, Z, levels=[0.5], colors=["#0f172a"], linewidths=2.0, linestyles="--")

    ax.scatter(
        X_tr[:, 0], X_tr[:, 1], c=y_tr, cmap="RdBu", edgecolors="#0f172a",
        s=36, linewidths=0.7, label="Train points"
    )
    ax.scatter(
        X_te[:, 0], X_te[:, 1], c=y_te, cmap="RdBu", edgecolors="#facc15",
        s=52, linewidths=1.3, marker="^", label="Test points"
    )
    cbar = fig.colorbar(cf, ax=ax, pad=0.02)
    cbar.set_label("P(class = 1)", fontsize=9)

    ax.set_title(
        f"scikit-learn RBF-SVM Decision Boundary (C={c_reg}, gamma={gamma}) | Test acc={acc*100:.1f}% ({n_sv} SVs)",
        fontsize=10.5, fontweight="bold", pad=10,
    )
    ax.set_xlabel("Feature x1")
    ax.set_ylabel("Feature x2")
    ax.legend(loc="upper right", frameon=True, fontsize=8.5)
    ax.spines[["top", "right"]].set_visible(False)

    plt.tight_layout()
    buf = io.StringIO()
    fig.savefig(buf, format="svg", bbox_inches="tight")
    plt.close(fig)
    return (acc, n_sv, buf.getvalue())
