# bambik on Diner — 2026-12-15, 35c58258

11th Gen Intel(R) Core(TM) i7-11850H @ 2.50GHz, 16 threads, 61 GB; Chrome/159.0.8154.58; node v22.22.1; 1701 s.

### View model in node: one feed's reads per station (ms)

| station    | 1×    | 4×    | 16×    | 64×     | growth |
| ---------- | ----- | ----- | ------ | ------- | ------ |
| Magazyn    | 0.41  | 2.072 | 8.134  | 38.094  | 1.08   |
| Sala       | 0.449 | 2.019 | 10.258 | 41.975  | 1.1    |
| Kuchnia    | 0.071 | 0.338 | 1.819  | 10.233  | 1.2    |
| Wydawka    | 0.035 | 0.138 | 0.643  | 3.006   | 1.07   |
| Raport     | 0.15  | 0.724 | 3.54   | 17.958  | 1.15   |
| Statystyki | 0.783 | 4.109 | 24.778 | 153.834 | 1.27   |

The costliest reads at the largest scale:

| read                    | 1×    | 4×    | 16×    | 64×     | growth |
| ----------------------- | ----- | ----- | ------ | ------- | ------ |
| Statystyki: soughtSales | 0.759 | 4.024 | 24.417 | 152.051 | 1.28   |
| Magazyn: stockPage      | 0.172 | 1.026 | 4.229  | 20.87   | 1.14   |
| Sala: menuPage          | 0.163 | 0.836 | 5.343  | 20.128  | 1.18   |
| Raport: paidPage        | 0.063 | 0.363 | 1.982  | 10.366  | 1.23   |
| Sala: isLastPage        | 0.055 | 0.247 | 0.998  | 4.72    | 1.07   |
| Sala: pageLine          | 0.054 | 0.217 | 1.008  | 4.713   | 1.08   |
| Magazyn: pageLine       | 0.057 | 0.292 | 0.95   | 4.652   | 1.04   |
| Sala: seatings          | 0.043 | 0.187 | 0.851  | 4.375   | 1.11   |
| Magazyn: isFirstPage    | 0.06  | 0.259 | 0.963  | 4.356   | 1.02   |
| Magazyn: searchState    | 0.064 | 0.24  | 1      | 4.229   | 1.01   |

Generating the day (`dayAt`): 1× 2.25 ms, 4× 12.18 ms, 16× 25.41 ms, 64× 93.33 ms.

### Responsiveness: what one doing costs the browser (ms)

Everything the main thread does from the doing to the frame that shows it; the split is the median at full speed, the rest being painting, compositing and the browser's own — a frame with nothing done is its floor. The budget is on the 95th percentile at a quarter of the speed: 100 ms for something done, 16 ms for a second passing, 1 s for the start.

| done                                     | n  | p50   | p95   | script / style / layout / rest | p50 at ¼ | p95 at ¼ | budget   |
| ---------------------------------------- | -- | ----- | ----- | ------------------------------ | -------- | -------- | -------- |
| stock: a portion more                    | 30 | 11.88 | 15.54 | 3.49 / 1.11 / 0.56 / 6.4       | 40.51    | 57.62    | within   |
| stock: a portion fewer                   | 30 | 11.13 | 13.83 | 3.64 / 0.77 / 0.37 / 6.46      | 36.36    | 50.55    | within   |
| stock: a key in a portion count          | 30 | 5.9   | 7.23  | 2.3 / 0.03 / 0.25 / 3.19       | 20.54    | 31.96    | within   |
| stock: a key in a price                  | 30 | 5.22  | 6.46  | 2.17 / 0 / 0.21 / 2.78         | 19.77    | 25.66    | within   |
| stock: a page turned                     | 30 | 35.15 | 44.21 | 12.11 / 5.87 / 2.61 / 15.07    | 159.97   | 214.19   | over 100 |
| stock: a group picked                    | 30 | 43.54 | 57.16 | 12.12 / 8.13 / 3.32 / 18.49    | 177.74   | 217.39   | over 100 |
| stock: a key in the search               | 32 | 9.51  | 38.7  | 4.02 / 0.26 / 0.3 / 4.8        | 27.98    | 136.86   | over 100 |
| hall: a dish added                       | 30 | 8.27  | 14.47 | 4.21 / 0.12 / 0.43 / 3.45      | 25.35    | 44.65    | within   |
| hall: a portion more on a line           | 30 | 11.19 | 14.9  | 4.84 / 1 / 0.59 / 4.79         | 38.38    | 50.38    | within   |
| hall: a portion fewer on a line          | 30 | 10.84 | 14.13 | 4.6 / 0.84 / 0.48 / 4.75       | 34.45    | 38.69    | within   |
| hall: a table picked                     | 30 | 8.98  | 10.94 | 4.23 / 1.14 / 0.89 / 3.13      | 35.43    | 42.5     | within   |
| hall: a page turned                      | 30 | 11.87 | 15.83 | 5.71 / 1.05 / 0.73 / 4.51      | 42.27    | 68.91    | within   |
| hall: a group picked                     | 30 | 12.56 | 15.15 | 4.56 / 1.9 / 0.73 / 5.23       | 50.53    | 59.25    | within   |
| hall: a key in the search                | 32 | 8.89  | 14.28 | 4.7 / 0.37 / 0.8 / 2.85        | 33.1     | 55.92    | within   |
| kitchen: a page turned                   | 30 | 20.86 | 27.39 | 8.4 / 3.13 / 1.66 / 7.36       | 78.73    | 117.91   | over 100 |
| kitchen: a line plated                   | 7  | 7.35  | 9.05  | 1.84 / 1.06 / 0.45 / 3.69      | 25.69    | 27.98    | within   |
| kitchen: an order passed on, asked       | 12 | 9.8   | 13.74 | 0.61 / 4.1 / 0.64 / 4.68       | 38.51    | 58.03    | within   |
| kitchen: an order passed on, confirmed   | 12 | 38.35 | 45.83 | 3.9 / 11.2 / 3.3 / 19.28       | 114.28   | 147.4    | over 100 |
| pass: a payment, asked                   | 10 | 6.63  | 11.04 | 0.67 / 2.12 / 0.48 / 3.59      | 24.13    | 46.91    | within   |
| pass: a payment, confirmed               | 10 | 27.35 | 28.87 | 2.33 / 7.79 / 1.9 / 14.92      | 59.34    | 85.32    | within   |
| report: a page turned                    | 30 | 6.3   | 9.57  | 2.07 / 0.88 / 0.61 / 2.8       | 20.11    | 25.21    | within   |
| statistics: a page turned                | 30 | 8.2   | 9.82  | 3.41 / 0.98 / 0.64 / 3.22      | 25.51    | 36.35    | within   |
| statistics: a group picked               | 30 | 10.2  | 12.53 | 3.71 / 2.02 / 0.62 / 4.04      | 39.15    | 49.44    | within   |
| statistics: a key in the search          | 32 | 6.4   | 9.18  | 3.25 / 0.19 / 0.66 / 2.28      | 22.94    | 32.87    | within   |
| app: a frame with nothing done           | 6  | 0.5   | 0.62  | 0.05 / 0 / 0 / 0.43            | 0.93     | 1.2      | within   |
| app: a second passes at Magazyn          | 6  | 0.99  | 1.6   | 0.21 / 0 / 0 / 0.81            | 2.51     | 4.76     | within   |
| app: a second passes at Sala             | 6  | 1.01  | 1.45  | 0.24 / 0 / 0 / 0.77            | 1.9      | 2.83     | within   |
| app: a second passes at Kuchnia          | 6  | 1.26  | 1.56  | 0.37 / 0 / 0 / 0.88            | 2.55     | 3.4      | within   |
| app: a second passes at Wydawka          | 6  | 1.11  | 1.71  | 0.23 / 0 / 0 / 0.9             | 2.68     | 20.35    | over 16  |
| app: a second passes at Raport           | 6  | 1.77  | 2.46  | 0.29 / 0 / 0 / 1.59            | 3.49     | 5.77     | within   |
| app: a second passes at Statystyki       | 6  | 1.35  | 2.07  | 0.17 / 0 / 0 / 1.2             | 3.2      | 4.32     | within   |
| app: switched to Magazyn                 | 20 | 29.34 | 32.23 | 5.04 / 9.01 / 3.1 / 11.99      | 136.78   | 155.77   | over 100 |
| app: switched to Sala                    | 20 | 24.56 | 32.33 | 6.69 / 5.73 / 1.83 / 10.49     | 111.99   | 167.63   | over 100 |
| app: switched to Kuchnia                 | 20 | 17.34 | 23.84 | 3.07 / 5.56 / 1.79 / 7         | 84.55    | 113.21   | over 100 |
| app: switched to Wydawka                 | 20 | 12.89 | 15.26 | 2.13 / 3.34 / 1.04 / 6.34      | 55.09    | 76.29    | within   |
| app: switched to Raport                  | 20 | 9.46  | 12.37 | 1.86 / 2.6 / 0.77 / 4.37       | 39.83    | 50.91    | within   |
| app: switched to Statystyki              | 20 | 13.93 | 19.93 | 3.72 / 4.32 / 1.15 / 4.72      | 70.43    | 85.16    | within   |
| app: started, until it waits for its day | 6  | 49.14 | 56.95 | 37.73 / 1.17 / 0.17 / 9.79     | 193.34   | 201.26   | within   |
| app: started, the day drawn              | 6  | 65.8  | 70.28 | 33.12 / 4.14 / 13.07 / 15.98   | 263.97   | 286.28   | within   |

Where the time of a station's doings goes (CPU profile, self time by layer):

| station    | ms profiled | view model | carrier | design system | browser | gc |
| ---------- | ----------- | ---------- | ------- | ------------- | ------- | -- |
| Stock      | 1652        | 4%         | 18%     | 30%           | 44%     | 4% |
| Hall       | 1005        | 13%        | 30%     | 7%            | 45%     | 5% |
| Kitchen    | 831         | 2%         | 17%     | 24%           | 55%     | 3% |
| Pass       | 301         | 1%         | 6%      | 18%           | 73%     | 1% |
| Report     | 113         | 4%         | 18%     | 8%            | 66%     | 3% |
| Statistics | 396         | 21%        | 15%     | 11%           | 49%     | 4% |

Stock, the functions that took most: (program) 683.08 ms; scrollToTab (node_modules/@material/web/tabs/internal/tabs.js) 75.71 ms; (garbage collector) 64.67 ms; showStringImpl (Data.Show) 38.39 ms; setAttribute 33.75 ms.
Hall, the functions that took most: (program) 407.27 ms; (garbage collector) 50.59 ms; getBoundingClientRect 34.37 ms; (anonymous) (Effect) 22.19 ms; setAttribute 21.31 ms.
Kitchen, the functions that took most: (program) 436.24 ms; animate 49.76 ms; showModal 35.23 ms; setAttribute 22.82 ms; (garbage collector) 21.51 ms.
Pass, the functions that took most: (program) 212.56 ms; animate 17.44 ms; showModal 15.76 ms; setAttribute 6.85 ms; (anonymous) 2.78 ms.
Report, the functions that took most: (program) 70.88 ms; (garbage collector) 3.34 ms; (anonymous) (Effect) 2.07 ms; setAttribute 1.89 ms; getBoundingClientRect 1.85 ms.
Statistics, the functions that took most: (program) 181.16 ms; (anonymous) (Data.Ord) 22.52 ms; (garbage collector) 16.34 ms; getAnimations 9.66 ms; getBoundingClientRect 7.09 ms.

No exception and no console warning.

### Large data: a station alone on days of growing load (ms)

The standard day is 1×; 64× is 19456 dishes, 2688 tables and 16128 orders. Growth is the exponent k of cost ≈ c·scale^k: 0 is flat, 1 linear, above 1 a finding. A cost is everything the main thread did up to the frame that shows the change, painting and compositing included; a second of a station with no clock is a frame with nothing done.

| station    | measured        | 1×     | 4×     | 16×    | 64×    | growth |
| ---------- | --------------- | ------ | ------ | ------ | ------ | ------ |
| Stock      | drawn           | 128.62 | 134.35 | 169.67 | 302.99 | 0.2    |
| Stock      | a second passes | 0.72   | 0.79   | 0.7    | 0.6    | -0.05  |
| Stock      | a portion more  | 11.74  | 16.17  | 30.11  | 89.86  | 0.49   |
| Stock      | DOM nodes       | 6979   | 6987   | 6987   | 6987   | 0      |
| Stock      | heap (MB)       | 6      | 6.9    | 7.7    | 22.6   | 0.29   |
| Hall       | drawn           | 99.36  | 141.6  | 281.36 | 775.25 | 0.49   |
| Hall       | a second passes | 0.92   | 1.07   | 1.04   | 1.61   | 0.12   |
| Hall       | a dish added    | 7.62   | 12.88  | 32.99  | 111.99 | 0.65   |
| Hall       | DOM nodes       | 2625   | 5289   | 15945  | 54173  | 0.73   |
| Hall       | heap (MB)       | 6.3    | 7.9    | 14.8   | 34.6   | 0.41   |
| Kitchen    | drawn           | 88.23  | 93.68  | 117.08 | 189.52 | 0.18   |
| Kitchen    | a second passes | 1.26   | 1.04   | 1.24   | 1.29   | 0.02   |
| Kitchen    | a page turned   | 23.26  | 23.39  | 23.27  | 31.81  | 0.07   |
| Kitchen    | DOM nodes       | 3409   | 3266   | 3448   | 3019   | -0.02  |
| Kitchen    | heap (MB)       | 4.8    | 5.5    | 8.9    | 13.1   | 0.25   |
| Pass       | drawn           | 62.57  | 69.7   | 95.44  | 159.9  | 0.23   |
| Pass       | a second passes | 1.72   | 0.96   | 1.34   | 1.26   | -0.04  |
| Pass       | a payment taken | 34.92  | 37.63  | 35.78  | 40.78  | 0.03   |
| Pass       | DOM nodes       | 1021   | 1023   | 1023   | 1023   | 0      |
| Pass       | heap (MB)       | 5.1    | 5.2    | 6.3    | 16.7   | 0.27   |
| Report     | drawn           | 56.82  | 66.4   | 89.72  | 169    | 0.26   |
| Report     | a second passes | 1.12   | 0.95   | 1.02   | 1.14   | 0.01   |
| Report     | a page turned   | 7.27   | 7.19   | 10.47  | 20.28  | 0.25   |
| Report     | DOM nodes       | 376    | 376    | 376    | 376    | 0      |
| Report     | heap (MB)       | 4.8    | 5.5    | 6.1    | 14.6   | 0.25   |
| Statistics | drawn           | 74.08  | 92.94  | 154.02 | 400.51 | 0.4    |
| Statistics | a second passes | 0.55   | 0.78   | 0.81   | 0.63   | 0.03   |
| Statistics | a page turned   | 8.36   | 12.5   | 27.13  | 95.47  | 0.58   |
| Statistics | DOM nodes       | 999    | 999    | 999    | 999    | 0      |
| Statistics | heap (MB)       | 4.8    | 7.3    | 11.9   | 40.9   | 0.5    |

Where drawing the day at 64× goes (CPU profile, self time by layer):

| station    | ms profiled | view model | carrier | design system | browser | gc  |
| ---------- | ----------- | ---------- | ------- | ------------- | ------- | --- |
| Stock      | 356         | 47%        | 20%     | 18%           | 8%      | 7%  |
| Hall       | 919         | 21%        | 37%     | 14%           | 21%     | 8%  |
| Kitchen    | 210         | 52%        | 10%     | 13%           | 15%     | 10% |
| Pass       | 187         | 54%        | 8%      | 10%           | 18%     | 11% |
| Report     | 190         | 60%        | 7%      | 8%            | 13%     | 12% |
| Statistics | 456         | 75%        | 4%      | 7%            | 5%      | 9%  |

With pagination off, everything listed is on screen. A row's cost is the difference to the paged station over the difference in rows:

| station    | scale | listed | drawn   | per row | a second passes | per row | DOM nodes |
| ---------- | ----- | ------ | ------- | ------- | --------------- | ------- | --------- |
| Stock      | 1×    | 304    | 997.45  | 2.955   | 0.91            | 0.001   | 164267    |
| Stock      | 4×    | 1216   | 3474.22 | 2.769   | 1.85            | 0.001   | 728760    |
| Hall       | 1×    | 346    | 164.55  | 0.233   | 1.13            | 0.001   | 6823      |
| Hall       | 4×    | 1384   | 432.31  | 0.244   | 1.09            | 0       | 23167     |
| Kitchen    | 1×    | 20     | 101.08  | 1.285   | 1.62            | 0.036   | 6208      |
| Kitchen    | 4×    | 80     | 210.13  | 1.664   | 3.01            | 0.028   | 22468     |
| Pass       | 1×    | 10     | 63.09   | —       | 1.04            | —       | 1021      |
| Pass       | 4×    | 40     | 97.53   | 0.928   | 2.11            | 0.038   | 2521      |
| Report     | 1×    | 220    | 97.84   | 0.196   | 2.02            | 0.004   | 2673      |
| Report     | 4×    | 877    | 214     | 0.17    | 2.97            | 0.002   | 9900      |
| Statistics | 1×    | 263    | 121.09  | 0.187   | 0.59            | 0       | 3517      |
| Statistics | 4×    | 1040   | 304.74  | 0.206   | 0.65            | 0       | 11287     |

### Correctness under stress: a random walk against the view model

3000 steps of real input (seed 20261120, 379 s): after every one the station on screen read exactly what the view model says of the reference model. The day ended with 310 orders, 288 of them paid.

Done along the way: open ×1177, next page ×326, previous page ×239, add ×186, search ×162, order ×159, serve table ×136, plate ×125, stock + ×76, stock − ×64, price of ×61, group ×60, portions of ×53, line + ×48, zero ×45, send ×41, remove ×27, line − ×15.

No exception and no console warning.

### Races: the application driven faster than a person can

- holds: twelve clicks on a dish with no wait between them are one click: one portion on the order
- holds: three dishes clicked with no wait between them are each a portion on the order
- holds: three digits typed while 4 seconds pass stay as typed, the caret after them
- holds: and are the stock when the stockroom is come back to
- holds: a dish and a table clicked while the order was on its way are overwritten by its answer: the order goes as it was sent, the dish stays in stock, the table it was sent from is served
- holds: the last page losing its only row falls back to the page before
- holds: a payment confirmed twice at once is taken once

No exception and no console warning.

### Reliability: left running

6900 random clicks over 240 s under the clock, sampled every 25 after a forced collection. The slope is over the second half of the run:

|           | first sample | last sample | slope per minute |
| --------- | ------------ | ----------- | ---------------- |
| heap (MB) | 6            | 9.4         | 0.34             |
| DOM nodes | 8843         | 15762       | 573.13           |
| listeners | 887          | 2348        | 70.29            |

What one doing leaves behind for good (twenty of them between two forced collections, a station alone):

| done                      | DOM nodes | listeners | heap (KB) |
| ------------------------- | --------- | --------- | --------- |
| stockroom: a page turned  | 0.1       | 0         | 21.4      |
| hall: a page turned       | -0.1      | 0         | 19.7      |
| hall: a group picked      | 0         | 0         | 14.8      |
| hall: a table picked      | 0         | 0         | 6.6       |
| kitchen: a page turned    | 0         | 0         | 19.8      |
| report: a page turned     | -0.1      | 0         | 11.6      |
| statistics: a page turned | -0.1      | 0         | 12.1      |

900 station switches after a warm-up of twelve: heap 6.6 → 7.2 MB, DOM nodes 12726 → 12726, listeners 1289 → 1289.

The clock, watched for 60 s with the hall open: 1 of its seconds pass in a second. Across 7.2 s with the page frozen for 6 of them it counted 1.

No exception and no console warning.

### Application size: synthetic applications of growing width

Each station is a display, an editor, a keyed table of five rows and three buttons with their handlers and conclusions; one model, one knot. Compile time is for the two modules (view and view model), over the 0.3 s the compiler needs with nothing to do. Growth is the exponent against the number of stations.

|                                   | 6 stations | 12 stations | 24 stations | 48 stations | growth |
| --------------------------------- | ---------- | ----------- | ----------- | ----------- | ------ |
| compile (s)                       | 0.3        | 0.9         | 2.8         | 10          | 1.68   |
| bundle, minified (KB)             | 503.6      | 527.8       | 606.4       | 882.5       | 0.26   |
| bundle, gzipped (KB)              | 96.4       | 98.6        | 103.1       | 112.4       | 0.07   |
| drawn (ms)                        | 58.64      | 72.44       | 78.37       | 96.4        | 0.23   |
| DOM nodes                         | 1104       | 1512        | 2328        | 3960        | 0.62   |
| a tick fed, one station open (ms) | 1.89       | 2.02        | 2.54        | 2.38        | 0.13   |
| a button clicked (ms)             | 5.21       | 6.15        | 5.53        | 6.13        | 0.06   |

No exception and no console warning.

