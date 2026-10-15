# mcmcConvergenceGraph

`mcmcConvergenceGraph` is an R package for the MCMC convergence graph
diagnostic. The graph-based diagnostic  computes pairwise R-hat values between chains and summarises them in a graph, revealing sets of chains that explore the same posterior mode. 



## Installation

`mcmcConvergenceGraph` is currently available as a development package from
GitHub.

You can install it with:

```r
install.packages("devtools")

devtools::install_github("chain-diagnostics/mcmc-convergence-graph")
```

Experiment paper scripts are in [`paper_experiment/`](paper_experiment/).

## How to cite

If you use this package, please cite the following preprint:

Gu, C. C., Lakatos, E., & Hamis, S. (2026).  
*The MCMC convergence graph: a diagnostic for multimodal posteriors*.  
arXiv:2609.37352 [stat.ME]. https://doi.org/10.48550/arXiv.2609.37352

```bibtex
@misc{gu2026mcmc,
  title         = {The MCMC convergence graph: a diagnostic for multimodal posteriors},
  author        = {Gu, Cici Chen and Lakatos, Eszter and Hamis, Sara},
  year          = {2026},
  eprint        = {2609.37352},
  archivePrefix = {arXiv},
  primaryClass  = {stat.ME},
  doi           = {10.48550/arXiv.2609.37352},
  url           = {https://doi.org/10.48550/arXiv.2609.37352}
}
```

## License

MIT
