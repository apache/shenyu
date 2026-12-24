### mixed -- known tenant (X-Tenant: tenant-0)

| path | tenants | fallback | us/op (mean +/- CI) |
|---|---|---|---|
| linear | 50 | 1 | 16.891 +/- 4.077 |
| linear | 200 | 1 | 63.548 +/- 6.844 |
| linear | 500 | 1 | 153.715 +/- 12.838 |

| indexed | 50 | 1 | 0.637 +/- 0.050 |
| indexed | 200 | 1 | 0.591 +/- 0.060 |
| indexed | 500 | 1 | 0.609 +/- 0.059 |

| linear | 50 | 10 | 17.437 +/- 1.895 |
| linear | 200 | 10 | 60.984 +/- 4.048 |
| linear | 500 | 10 | 150.760 +/- 11.102 |

| indexed | 50 | 10 | 2.556 +/- 0.250 |
| indexed | 200 | 10 | 2.559 +/- 0.399 |
| indexed | 500 | 10 | 2.549 +/- 0.327 |

### mixed -- unknown tenant (X-Tenant: no-such-tenant)

| path | tenants | fallback | us/op (mean +/- CI) |
|---|---|---|---|
| linear | 50 | 1 | 14.713 +/- 2.200 |
| linear | 200 | 1 | 67.958 +/- 10.049 |
| linear | 500 | 1 | 186.589 +/- 22.297 |

| indexed | 50 | 1 | 0.300 +/- 0.035 |
| indexed | 200 | 1 | 0.296 +/- 0.031 |
| indexed | 500 | 1 | 0.323 +/- 0.054 |

| linear | 50 | 10 | 18.785 +/- 3.108 |
| linear | 200 | 10 | 72.859 +/- 9.411 |
| linear | 500 | 10 | 155.585 +/- 15.718 |

| indexed | 50 | 10 | 2.504 +/- 0.385 |
| indexed | 200 | 10 | 2.350 +/- 0.390 |
| indexed | 500 | 10 | 2.498 +/- 0.429 |

### pathOnly -- not partitionable, the index must not regress

| path | tenants | fallback | us/op (mean +/- CI) |
|---|---|---|---|
| linear | 50 | 1 | 12.501 +/- 1.970 |
| linear | 200 | 1 | 44.945 +/- 5.915 |
| linear | 500 | 1 | 110.249 +/- 12.286 |

| indexed | 50 | 1 | 10.901 +/- 1.123 |
| indexed | 200 | 1 | 42.161 +/- 3.784 |
| indexed | 500 | 1 | 110.887 +/- 14.020 |

| linear | 50 | 10 | 12.636 +/- 0.865 |
| linear | 200 | 10 | 46.269 +/- 3.683 |
| linear | 500 | 10 | 107.270 +/- 7.531 |

| indexed | 50 | 10 | 13.387 +/- 1.740 |
| indexed | 200 | 10 | 45.521 +/- 4.896 |
| indexed | 500 | 10 | 114.089 +/- 15.372 |

