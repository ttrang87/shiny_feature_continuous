"""Shiny adapter for fishmoon1234/DAG-GNN (Yu et al., ICML 2019).

Loads the user's clone without modifying it. Original model classes, loss
functions and train() are used verbatim. Only experiment I/O and reporting
are replaced; no ground-truth graph is assumed for uploaded observations.
"""
import argparse
import ast
import json
import math
from pathlib import Path
from types import SimpleNamespace
import sys
import time


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--repo', required=True)
    parser.add_argument('--input', required=True)
    parser.add_argument('--output', required=True)
    parser.add_argument('--epochs', type=int, default=30)
    parser.add_argument('--iterations', type=int, default=3)
    parser.add_argument('--hidden', type=int, default=16)
    parser.add_argument('--batch-size', type=int, default=512)
    parser.add_argument('--threshold', type=float, default=0.3)
    parser.add_argument('--sparsity', type=float, default=0.)
    parser.add_argument('--seed', type=int, default=42)
    opts = parser.parse_args()
    if min(opts.epochs, opts.iterations, opts.hidden, opts.batch_size) < 1:
        raise ValueError('Training counts must be positive.')
    if not math.isfinite(opts.threshold) or opts.threshold <= 0:
        raise ValueError('Threshold must be positive and finite.')
    if not math.isfinite(opts.sparsity) or opts.sparsity < 0:
        raise ValueError('Sparsity must be nonnegative and finite.')
    src = Path(opts.repo).resolve() / 'src'
    for filename in ('train.py', 'modules.py', 'utils.py'):
        if not (src / filename).is_file():
            raise ValueError(f'Missing cloned source: {src / filename}')
    sys.path.insert(0, str(src))
    sys.dont_write_bytecode = True
    import numpy as np
    import pandas as pd
    import networkx as nx
    import torch
    import torch.nn.functional as F
    from torch.utils.data import TensorDataset, DataLoader
    import utils
    import modules

    torch.set_num_threads(1)
    torch.manual_seed(opts.seed)
    np.random.seed(opts.seed)
    frame = pd.read_csv(opts.input)
    values = frame.to_numpy(dtype=np.float64)
    if values.shape[0] < 10 or values.shape[1] < 2:
        raise ValueError('At least 10 training rows and two variables are required.')
    if not np.isfinite(values).all():
        raise ValueError('Training data contains missing or infinite values.')
    scale = values.std(axis=0, ddof=1)
    if (scale == 0).any():
        raise ValueError('Remove constant training columns before running DAG-GNN.')
    # Standardization is local to DAG-GNN and uses training observations only.
    values = (values - values.mean(axis=0)) / scale
    n, d = values.shape
    tensor = torch.from_numpy(values[:, :, None]).double()
    loader = DataLoader(TensorDataset(tensor, tensor), batch_size=opts.batch_size)
    adj = np.zeros((d, d))
    encoder = modules.MLPEncoder(d, 1, opts.hidden, 1, adj,
                                 batch_size=opts.batch_size).double()
    decoder = modules.MLPDecoder(d, 1, 1, encoder, d, opts.batch_size,
                                 opts.hidden).double()
    optimizer = torch.optim.Adam(list(encoder.parameters()) + list(decoder.parameters()), lr=3e-3)
    scheduler = torch.optim.lr_scheduler.StepLR(optimizer, step_size=200, gamma=1.)
    args = SimpleNamespace(cuda=False, lr=3e-3, tau_A=opts.sparsity,
                           graph_threshold=opts.threshold, data_variable_size=d,
                           x_dims=1, use_A_connect_loss=0, use_A_positiver_loss=0,
                           save_folder=False)
    namespace = dict(vars(utils))
    namespace.update(np=np, torch=torch, F=F, time=time, math=math,
                     encoder=encoder, decoder=decoder, optimizer=optimizer,
                     scheduler=scheduler, args=args, train_loader=loader,
                     rel_rec=None, rel_send=None,
                     prox_plus=torch.nn.Threshold(0., 0.))
    # Ground-truth accuracy is a synthetic-experiment report, not a training
    # objective. Disable it rather than invent a ground-truth graph.
    namespace['count_accuracy'] = lambda *_: (float('nan'),) * 5
    tree = ast.parse((src / 'train.py').read_text(encoding='utf-8-sig'))
    names = {'_h_A', 'stau', 'update_optimizer', 'train'}
    functions = [node for node in tree.body if isinstance(node, ast.FunctionDef) and node.name in names]
    if {node.name for node in functions} != names:
        raise ValueError('The cloned train.py has an unsupported structure.')
    exec(compile(ast.Module(body=functions, type_ignores=[]), str(src / 'train.py'), 'exec'), namespace)

    # Original augmented-Lagrangian schedule from train.py. Limits are exposed
    # in the tab. Return the final optimized adjacency, not an earlier graph
    # chosen solely by reconstruction loss before the DAG constraint converged.
    c_a, lambda_a, h_old = 1., 0., np.inf
    best_loss = np.inf
    total_epochs = 0
    h_new = torch.tensor(1.)
    for step in range(opts.iterations):
        while c_a < 1e20:
            for epoch in range(opts.epochs):
                loss, _, _, _, origin = namespace['train'](
                    epoch, best_loss, None, lambda_a, c_a, optimizer)
                total_epochs += 1
                if not math.isfinite(loss):
                    raise ValueError('Training diverged; loss is not finite.')
                best_loss = min(best_loss, loss)
                print(f'Progress: iteration {step + 1}/{opts.iterations}, epoch {epoch + 1}/{opts.epochs}', flush=True)
            if loss > 2 * best_loss:
                break
            h_new = namespace['_h_A'](origin.detach(), d).item()
            if h_new > 0.25 * h_old:
                c_a *= 10
            else:
                break
        h_old = float(h_new)
        lambda_a += c_a * float(h_new)
        if float(h_new) <= 1e-8:
            break

    weights = torch.sinh(3 * encoder.adj_A).detach().cpu().numpy()
    if not np.isfinite(weights).all():
        raise ValueError('Training produced non-finite edge weights.')
    h_final = namespace['_h_A'](torch.from_numpy(weights), d).item()
    if not math.isfinite(h_final):
        raise ValueError('Training produced a non-finite acyclicity constraint.')
    raw = pd.DataFrame(weights, index=frame.columns, columns=frame.columns)
    raw.to_csv(Path(opts.output).with_suffix('.weights.csv'))
    weights[np.abs(weights) < opts.threshold] = 0
    np.fill_diagonal(weights, 0)
    pd.DataFrame(weights, index=frame.columns, columns=frame.columns).to_csv(opts.output)
    metadata = dict(rows=n, variables=d, epochs=total_epochs, h=h_final,
                    converged=h_final <= 1e-8,
                    is_dag=nx.is_directed_acyclic_graph(nx.DiGraph(weights)))
    Path(opts.output).with_suffix('.json').write_text(json.dumps(metadata), encoding='utf-8')
    print('DAG-GNN completed. ' + json.dumps(metadata), flush=True)


if __name__ == '__main__':
    main()
