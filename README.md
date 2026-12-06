# Communities in the Bitcoin Trust Network

Bitcoin users are anonymous, so traders on the Bitcoin OTC platform rate each other to flag fraudulent and risky counterparts. This project analyses that who-trusts-whom network: who the central users are, how trust is distributed and which communities form.

![R](https://img.shields.io/badge/R-276DC3?style=flat-square&logo=r&logoColor=white)
![igraph](https://img.shields.io/badge/igraph-2C9AB7?style=flat-square)
![ggplot2](https://img.shields.io/badge/ggplot2-2C5364?style=flat-square)
![R Markdown](https://img.shields.io/badge/R%20Markdown-0E2830?style=flat-square)
[![Full report](https://img.shields.io/badge/Read%20the%20full%20report-0E2830?style=flat-square&logo=markdown&logoColor=white)](Project.md)

---

## Data

[Bitcoin OTC trust network](https://snap.stanford.edu/data/soc-sign-bitcoin-otc.html) from Stanford SNAP: a weighted, signed, directed graph.

| | |
|---|---|
| Ratings (edges) | 35,592 |
| Positive ratings | 32,029 (90%) |
| Negative ratings | 3,563 (10%) |
| Rating scale | −10 (total distrust) to +10 (total trust) |

| Column | Meaning |
|---|---|
| `SOURCE` | id of the user giving the rating |
| `TARGET` | id of the user being rated |
| `RATING` | trust score from −10 to +10 |
| `TIME` | when the rating was given (seconds since epoch) |

<p float="left">
  <img src="https://github.com/gabrielecola/Bitcoin_Network/assets/103529789/3ce978e0-3e5d-4b91-9975-2c7c0fa76808" width="380"/>
  <img src="https://github.com/gabrielecola/Bitcoin_Network/assets/103529789/95dd9305-e555-436a-98f3-4fa03e1e8bf0" width="350"/>
</p>

---

## Analysis

1. **Centrality:** in-degree and out-degree of every user, and power-law fits of the degree distributions.
2. **Trust strength:** distribution of edge weights and the balance between positive and negative ratings.
3. **Key users:** the most trusted and most active accounts, ranked by strength and degree.
4. **Sampling:** induced subgraphs of 500 and 1,000 users, to keep community detection readable.
5. **Community detection** with the **Walktrap** algorithm, which uses random walks and works on directed graphs (unlike Fast Greedy). Quality is measured with **modularity**.

---

## Results

<img src="https://github.com/gabrielecola/Bitcoin_Network/assets/103529789/312fa8d0-6b5e-4918-9cd0-194e5ce83382" width="480"/>

- With 1,000 users, Walktrap separates two clear communities: a central one made mostly of positively rated users, and a peripheral one at the boundary of the network.
- Modularity falls as the subgraph grows, because a larger, more connected graph has less distinct groups.
- Better-rated users interact with more people: trust strength and in-degree grow together.

---

## Run it

Open `Bitcoin_Network.Rproj` in RStudio. The project uses `renv`, so the exact package versions are restored with:

```r
renv::restore()
```

Then knit `Project.Rmd`. The dataset is in `Dataset/soc-sign-bitcoinotc.csv`.
