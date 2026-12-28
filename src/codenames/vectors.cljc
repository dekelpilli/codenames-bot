(ns codenames.vectors
  "Cosine similarity over a flat array of 8-bit vectors, one row per word.")

(defn- magnitude [^bytes data ^long dims ^long row]
  (let [start (* row dims)
        end   (+ start dims)]
    (loop [i start total 0]
      (if (< i end)
        (let [x #?(:clj (long (aget data i)) :cljs (aget data i))]
          (recur (inc i) (+ total (* x x))))
        #?(:clj (Math/sqrt (double total)) :cljs (js/Math.sqrt total))))))

(defn table [data dims row-count]
  {:data data
   :dims dims
   :mags (double-array (mapv #(magnitude data dims %) (range row-count)))})

(defn- dot [^bytes data ^long start-a ^long start-b ^long dims]
  (loop [i 0 total 0]
    (if (< i dims)
      (recur (inc i)
             (+ total (* #?(:clj (long (aget data (+ start-a i))) :cljs (aget data (+ start-a i)))
                         #?(:clj (long (aget data (+ start-b i))) :cljs (aget data (+ start-b i))))))
      total)))

(defn similarity [{:keys [data ^doubles mags dims]} a b]
  (/ (dot data (* a dims) (* b dims) dims)
     (* (aget mags a) (aget mags b))))

(defn similarities
  "Similarity of `row` to each of the `n` rows starting at `from`."
  [{:keys [data ^doubles mags dims]} row from n]
  (let [out     (double-array n)
        start   (* row dims)
        row-mag (aget mags row)]
    (dotimes [i n]
      (let [other (+ from i)]
        (aset out i (double (/ (dot data start (* other dims) dims)
                               (* row-mag (aget mags other)))))))
    out))

(defn mean-and-deviation
  "The mean and standard deviation of an array."
  [^doubles xs]
  (let [n    (alength xs)
        mean (/ (areduce xs i total 0.0 (+ total (aget xs i))) n)]
    [mean (Math/sqrt (/ (areduce xs i total 0.0 (+ total (let [d (- (aget xs i) mean)] (* d d)))) n))]))
