(in-package :recurse.vert)

(prove:deftest test-allocation-rate-intervals
  (let ((stats (make-instance 'builtin-vert-stats))
        (second internal-time-units-per-second))
    (prove:is (sample-allocation-rate stats 0 10000000) nil
              "First sample establishes a baseline, excluding startup allocations")
    (prove:is (sample-allocation-rate stats (* 2 second) 14000000) 2.0
              "Four MB over two seconds is two MB/s")
    (prove:is (sample-allocation-rate stats (* 5 second) 20000000) 2.0
              "Delayed refresh uses actual elapsed time, not configured frequency")
    (prove:is (sample-allocation-rate stats (* 5 second) 21000000) nil
              "Same-tick refresh has no measurable rate")
    (prove:is (sample-allocation-rate stats (* 6 second) 22000000) 2.0
              "Same-tick allocations carry into the next interval")
    (prove:is (sample-allocation-rate stats (* 7 second) 22000000) 0.0
              "No new allocations reports zero")))

(prove:deftest test-allocation-rate-across-gc
  (let ((stats (make-instance 'builtin-vert-stats)))
    (sample-allocation-rate stats 0 (sb-ext:get-bytes-consed))
    ;; Keep the allocation observable without retaining it across the collection.
    (prove:is (aref (make-array 2000000 :element-type '(unsigned-byte 8)
                               :initial-element 42) 1999999)
              42 "Allocate a temporary two-MB buffer")
    (sb-ext:gc :full t)
    (prove:ok (>= (sample-allocation-rate stats internal-time-units-per-second
                                        (sb-ext:get-bytes-consed))
                  2.0)
              "Collected allocations still count toward allocation throughput")))

(prove:deftest test-memory-stats-display
  (let* ((stats (make-instance 'builtin-vert-stats))
         (strings (get-stats-strings stats)))
    (prove:is (aref strings 9) "alloc-mb/s: --"
              "HUD distinguishes an unavailable first rate from zero")
    (prove:ok (search "heap-mb: " (aref strings 8))
              "Heap occupancy remains a separate statistic")
    (prove:ok (search "GC-cpu-ms: " (aref strings 7))
              "GC runtime is labeled as CPU time, not pause latency")
    ;; Seed an interval without sleeping or changing global clocks/counters.
    (setf (slot-value stats 'last-allocation-timestamp)
          (- (get-internal-real-time) (* 2 internal-time-units-per-second))
          (slot-value stats 'last-measured-bytes-consed)
          (- (sb-ext:get-bytes-consed) 4000000)
          (slot-value stats 'next-refresh-timestamp-ms) 0)
    (let* ((line (aref (get-stats-strings stats) 9))
           (rate (read-from-string line nil nil :start (length "alloc-mb/s: "))))
      (prove:ok (and (numberp rate) (< 1.9 rate 2.1))
                "HUD displays allocation per elapsed second"))))
