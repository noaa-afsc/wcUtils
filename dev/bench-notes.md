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

# After Phase 5b (v0.3.0)
| expr | median | mem | vs baseline |
|---|---|---|---|
| read_histos | 49.4ms | 11.5MB | ~same (readr-bound) |
| read_locs | 17.1ms | 3.2MB | ~same |
| read_allmsg | 60.0ms | 19.4MB | ~same |
| tidy_timelines | 5.7ms | 3.8MB | 2.6x faster, 2.6x less memory |
| tidy_dive_depths | 10.8ms | 13.7MB | 1.1x faster, 36% less memory |
| tidy_time_at_depth | 10.5ms | 13.8MB | 1.2x faster, 36% less memory |
Readers keep all columns, so col_select (D4) offers no gain; parsing cost is readr's.
