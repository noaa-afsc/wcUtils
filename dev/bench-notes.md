# Baseline (2026-12-07, v0.2.0, M-series Mac, largest data-raw files)
| expr | median | mem |
|---|---|---|
| read_histos | 45.6ms | 8.9MB |
| read_locs | 19ms | 3.3MB |
| read_allmsg | 57.6ms | 19.6MB |
| tidy_timelines | 14.7ms | 9.7MB |
| tidy_dive_depths | 12ms | 21.4MB |
| tidy_time_at_depth | 12.4ms | 21.5MB |
No ECDHistos file in data-raw/, so read_ecdf is not benchmarked.
