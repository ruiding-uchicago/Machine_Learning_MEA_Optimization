"""Two-hidden-layer MLP regressor in PyTorch with a scikit-learn interface.

input -> Dense(neurons, ReLU) -> Dropout -> Dense(neurons, ReLU) -> Dropout -> Dense(1, linear)
Adam, MSE loss plus `l2 * sum(W**2)` on the two hidden weight matrices, N(0, init_std) init.
Inputs are expected to be standardized (models.pipeline adds the scaler); the target is
standardized inside fit. `epochs` is an upper bound: training stops when the loss on a
validation fraction (`val_fraction`) of the fit rows has not improved for `patience` epochs,
and the best weights are restored.
"""
from __future__ import annotations

import copy

import numpy as np
from sklearn.base import BaseEstimator, RegressorMixin

from . import config


class TorchMLP(RegressorMixin, BaseEstimator):
    def __init__(self, neurons=300, dropout=0.1, l2=1e-3, lr=1e-3, epochs=350, batch_size=16,
                 patience=config.ANN_TRAINING["patience"], val_fraction=config.ANN_TRAINING["val_fraction"],
                 init_std=config.ANN_TRAINING["init_std"], threads=config.ANN_TRAINING["threads"]):
        self.neurons, self.dropout, self.l2, self.lr = neurons, dropout, l2, lr
        self.epochs, self.batch_size, self.patience = epochs, batch_size, patience
        self.val_fraction, self.init_std, self.threads = val_fraction, init_std, threads

    def _build(self, n_in):
        import torch
        from torch import nn
        net = nn.Sequential(nn.Linear(n_in, self.neurons), nn.ReLU(), nn.Dropout(self.dropout),
                            nn.Linear(self.neurons, self.neurons), nn.ReLU(), nn.Dropout(self.dropout),
                            nn.Linear(self.neurons, 1))
        with torch.no_grad():
            for layer in (net[0], net[3]):
                layer.weight.normal_(0.0, self.init_std)
                layer.bias.normal_(0.0, self.init_std)
        return net

    def fit(self, X, y):
        import torch
        torch.set_num_threads(self.threads)
        X = np.asarray(X, dtype=np.float32)
        y = np.asarray(y, dtype=np.float32).ravel()
        self.n_features_in_ = X.shape[1]
        self.y_mean_, self.y_std_ = float(y.mean()), float(y.std()) or 1.0
        z = (y - self.y_mean_) / self.y_std_
        n = len(X)
        order = np.random.permutation(n)
        n_val = int(round(self.val_fraction * n)) if self.val_fraction and n >= 10 else 0
        val, tr = order[:n_val], order[n_val:]
        Xt, zt = torch.from_numpy(X[tr]), torch.from_numpy(z[tr])
        Xv, zv = torch.from_numpy(X[val]), torch.from_numpy(z[val])

        net = self._build(X.shape[1])
        opt = torch.optim.Adam(net.parameters(), lr=self.lr)
        mse = torch.nn.MSELoss()
        hidden = [net[0].weight, net[3].weight]
        best, best_state, wait = np.inf, None, 0
        for epoch in range(int(self.epochs)):
            net.train()
            for b in torch.randperm(len(tr)).split(int(self.batch_size)):
                opt.zero_grad()
                loss = mse(net(Xt[b]).squeeze(1), zt[b])
                if self.l2:
                    loss = loss + self.l2 * sum((w ** 2).sum() for w in hidden)
                loss.backward()
                opt.step()
            if not n_val:
                continue
            net.eval()
            with torch.no_grad():
                v = mse(net(Xv).squeeze(1), zv).item()
            if v < best:
                best, best_state, wait = v, copy.deepcopy(net.state_dict()), 0
            else:
                wait += 1
                if wait >= self.patience:
                    break
        if best_state is not None:
            net.load_state_dict(best_state)
        net.eval()
        self.net_, self.n_epochs_, self.val_loss_ = net, epoch + 1, best
        return self

    def predict(self, X):
        import torch
        torch.set_num_threads(self.threads)
        X = torch.from_numpy(np.asarray(X, dtype=np.float32))
        self.net_.eval()
        with torch.no_grad():
            out = self.net_(X).squeeze(1).numpy()
        return out * self.y_std_ + self.y_mean_
