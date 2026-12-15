Simulated runs: 548 (137 observers x 4 reps, 2-fold CV prior)

| procedure | cap rule | N | hard median abs err | hard within 3 pts | easy median abs err | easy within 3 pts | easy within 3 pts of achievable | capped | needs cap (truth) |
|---|---|---|---|---|---|---|---|---|---|
| qp_entropy_diffuse | p20 | 300 | 3.0 | 49% | 1.5 | 86% | 91% | 50% | 18% |
| qp_entropy_diffuse | p20 | 380 | 2.9 | 51% | 1.4 | 89% | 94% | 44% | 18% |
| qp_entropy_diffuse | p20 | 400 | 2.7 | 54% | 1.4 | 89% | 94% | 45% | 18% |
| qp_entropy_diffuse | p20 | 500 | 2.5 | 59% | 1.3 | 91% | 96% | 43% | 18% |
| qp_entropy_diffuse | p50 | 300 | 3.0 | 49% | 1.5 | 87% | 92% | 34% | 18% |
| qp_entropy_diffuse | p50 | 380 | 2.9 | 51% | 1.3 | 90% | 95% | 33% | 18% |
| qp_entropy_diffuse | p50 | 400 | 2.7 | 54% | 1.3 | 90% | 95% | 33% | 18% |
| qp_entropy_diffuse | p50 | 500 | 2.5 | 59% | 1.2 | 92% | 97% | 32% | 18% |
| qp_entropy_diffuse | pred | 300 | 3.0 | 49% | 1.5 | 87% | 92% | 34% | 18% |
| qp_entropy_diffuse | pred | 380 | 2.9 | 51% | 1.3 | 90% | 95% | 32% | 18% |
| qp_entropy_diffuse | pred | 400 | 2.7 | 54% | 1.3 | 90% | 95% | 32% | 18% |
| qp_entropy_diffuse | pred | 500 | 2.5 | 59% | 1.2 | 92% | 97% | 30% | 18% |
| qp_entropy_empirical | p20 | 300 | 2.5 | 59% | 1.4 | 89% | 94% | 40% | 18% |
| qp_entropy_empirical | p20 | 380 | 2.3 | 61% | 1.3 | 91% | 95% | 40% | 18% |
| qp_entropy_empirical | p20 | 400 | 2.3 | 61% | 1.3 | 90% | 94% | 39% | 18% |
| qp_entropy_empirical | p20 | 500 | 2.2 | 64% | 1.2 | 93% | 97% | 38% | 18% |
| qp_entropy_empirical | p50 | 300 | 2.5 | 59% | 1.3 | 90% | 95% | 27% | 18% |
| qp_entropy_empirical | p50 | 380 | 2.3 | 61% | 1.2 | 91% | 95% | 26% | 18% |
| qp_entropy_empirical | p50 | 400 | 2.3 | 61% | 1.2 | 91% | 96% | 26% | 18% |
| qp_entropy_empirical | p50 | 500 | 2.2 | 64% | 1.1 | 93% | 98% | 27% | 18% |
| qp_entropy_empirical | pred | 300 | 2.5 | 59% | 1.3 | 90% | 95% | 26% | 18% |
| qp_entropy_empirical | pred | 380 | 2.3 | 61% | 1.2 | 91% | 96% | 24% | 18% |
| qp_entropy_empirical | pred | 400 | 2.3 | 61% | 1.2 | 91% | 96% | 25% | 18% |
| qp_entropy_empirical | pred | 500 | 2.2 | 64% | 1.1 | 93% | 98% | 25% | 18% |
| qp_targetvar_empirical | p20 | 300 | 2.5 | 58% | 1.3 | 91% | 97% | 31% | 18% |
| qp_targetvar_empirical | p20 | 380 | 2.2 | 63% | 1.2 | 92% | 97% | 31% | 18% |
| qp_targetvar_empirical | p20 | 400 | 2.2 | 65% | 1.2 | 92% | 97% | 32% | 18% |
| qp_targetvar_empirical | p20 | 500 | 2.0 | 68% | 1.2 | 93% | 97% | 28% | 18% |
| qp_targetvar_empirical | p50 | 300 | 2.5 | 58% | 1.2 | 91% | 97% | 23% | 18% |
| qp_targetvar_empirical | p50 | 380 | 2.2 | 63% | 1.2 | 92% | 97% | 23% | 18% |
| qp_targetvar_empirical | p50 | 400 | 2.2 | 65% | 1.2 | 93% | 97% | 24% | 18% |
| qp_targetvar_empirical | p50 | 500 | 2.0 | 68% | 1.2 | 93% | 98% | 24% | 18% |
| qp_targetvar_empirical | pred | 300 | 2.5 | 58% | 1.2 | 91% | 97% | 23% | 18% |
| qp_targetvar_empirical | pred | 380 | 2.2 | 63% | 1.2 | 92% | 97% | 23% | 18% |
| qp_targetvar_empirical | pred | 400 | 2.2 | 65% | 1.2 | 93% | 97% | 24% | 18% |
| qp_targetvar_empirical | pred | 500 | 2.0 | 68% | 1.2 | 93% | 98% | 24% | 18% |
| staircases_65_95 | stair | 300 | 4.6 | 33% | 1.5 | 90% | 88% | 0% | 18% |
| staircases_65_95 | stair | 380 | 3.5 | 41% | 1.4 | 93% | 90% | 0% | 18% |
| staircases_65_95 | stair | 400 | 3.4 | 45% | 1.3 | 93% | 91% | 0% | 18% |
| staircases_65_95 | stair | 500 | 2.8 | 53% | 1.3 | 96% | 93% | 0% | 18% |
