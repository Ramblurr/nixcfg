(ns t3-dots-bridge.qr
  "QR codes for terminals: encode a string and draw it with Unicode half blocks.

  Byte mode at error correction level M, versions 1 to 40, after ISO/IEC 18004
  and Project Nayuki's reference generator. Babashka cannot load Java libraries
  such as ZXing, so this one is small and does only what pairing needs."
  (:require [clojure.string :as str]))

(def ^:private ecc-per-block
  "Error correction codewords in each block at level M, by version."
  [nil 10 16 26 18 24 16 18 22 22 26 30 22 22 24 24 28 28 26 26 26
   26 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28])

(def ^:private block-count
  "Error correction blocks at level M, by version."
  [nil 1 1 1 2 2 4 4 4 5 5 5 8 9 9 10 10 11 13 14 16
   17 17 18 20 21 23 25 26 28 29 31 33 35 37 38 40 43 45 47 49])

(defn- raw-modules
  "Modules left for data and error correction in a `version` symbol."
  [version]
  (let [aligns (+ 2 (quot version 7))]
    (cond-> (+ (* (+ (* 16 version) 128) version) 64)
      (>= version 2) (- (- (* (- (* 25 aligns) 10) aligns) 55))
      (>= version 7) (- 36))))

(defn- data-codewords [version]
  (- (quot (raw-modules version) 8) (* (ecc-per-block version) (block-count version))))

(defn- bits
  "The low `n` bits of `value`, most significant first, as 0 and 1."
  [value n]
  (map #(bit-and (bit-shift-right value %) 1) (range (dec n) -1 -1)))

(defn- gf*
  "Product of `x` and `y` in GF(2^8) modulo x^8 + x^4 + x^3 + x^2 + 1."
  [x y]
  (reduce (fn [z i]
            (bit-xor (bit-shift-left z 1) (* (bit-shift-right z 7) 0x11D)
                     (* (bit-and (bit-shift-right y i) 1) x)))
          0 (range 7 -1 -1)))

(defn- rs-divisor
  "Coefficients of the Reed-Solomon generator polynomial of `degree`, highest first, without the leading 1."
  [degree]
  (first (reduce (fn [[d root] _]
                   [(mapv #(bit-xor (gf* (d %) root) (get d (inc %) 0)) (range degree))
                    (gf* root 2)])
                 [(assoc (vec (repeat degree 0)) (dec degree) 1) 1]
                 (range degree))))

(defn- rs-remainder [data divisor]
  (reduce (fn [r b]
            (let [factor (bit-xor b (first r))]
              (mapv #(bit-xor %1 (gf* %2 factor)) (conj (subvec r 1) 0) divisor)))
          (vec (repeat (count divisor) 0))
          data))

(defn- char-count-bits [version] (if (< version 10) 8 16))

(defn- data-bytes
  "The data codewords of `bs` in a `version` symbol: mode, length, bytes, terminator and padding."
  [bs version]
  (let [capacity (* 8 (data-codewords version))
        payload (concat (bits 2r0100 4) (bits (count bs) (char-count-bits version))
                        (mapcat #(bits % 8) bs))
        payload (concat payload (repeat (min 4 (- capacity (count payload))) 0))
        payload (concat payload (repeat (mod (- (count payload)) 8) 0))]
    (->> (partition 8 payload)
         (map #(reduce (fn [acc b] (+ (* 2 acc) b)) 0 %))
         (#(concat % (cycle [0xEC 0x11])))
         (take (data-codewords version))
         vec)))

(defn- interleave-all [colls]
  (for [i (range (apply max (map count colls))) coll colls :when (< i (count coll))]
    (coll i)))

(defn- with-ecc
  "`data` split into blocks, each with its error correction, interleaved as the symbol stores them."
  [data version]
  (let [n (block-count version)
        ecc-len (ecc-per-block version)
        raw (quot (raw-modules version) 8)
        short-blocks (- n (mod raw n))
        lens (map #(- (+ (quot raw n) (if (< % short-blocks) 0 1)) ecc-len) (range n))
        blocks (map #(subvec data %1 (+ %1 %2)) (reductions + 0 lens) lens)
        divisor (rs-divisor ecc-len)]
    (concat (interleave-all blocks)
            (interleave-all (map #(rs-remainder % divisor) blocks)))))

(defn- alignment-positions [version]
  (if (= 1 version)
    []
    (let [n (+ 2 (quot version 7))
          step (* 2 (quot (+ (* 8 version) (* 3 n) 5) (- (* 4 n) 4)))
          size (+ 17 (* 4 version))]
      (vec (cons 6 (reverse (take (dec n) (iterate #(- % step) (- size 7)))))))))

(defn- format-cells
  "Both copies of the format information for level M and `mask`, plus the dark module."
  [size mask]
  (let [rem (reduce (fn [r _] (bit-xor (bit-shift-left r 1) (* (bit-shift-right r 9) 0x537)))
                    mask (range 10))
        word (bit-xor (bit-or (bit-shift-left mask 10) rem) 0x5412)
        bit? #(odd? (bit-shift-right word %))]
    (concat (for [i (range 6)] [[8 i] (bit? i)])
            [[[8 7] (bit? 6)] [[8 8] (bit? 7)] [[7 8] (bit? 8)]]
            (for [i (range 9 15)] [[(- 14 i) 8] (bit? i)])
            (for [i (range 8)] [[(- size 1 i) 8] (bit? i)])
            (for [i (range 8 15)] [[8 (+ size -15 i)] (bit? i)])
            [[[8 (- size 8)] true]])))

(defn- version-cells [version size]
  (when (>= version 7)
    (let [rem (reduce (fn [r _] (bit-xor (bit-shift-left r 1) (* (bit-shift-right r 11) 0x1F25)))
                      version (range 12))
          word (bit-or (bit-shift-left version 12) rem)]
      (for [i (range 18)
            :let [a (+ size -11 (mod i 3)) b (quot i 3) dark? (odd? (bit-shift-right word i))]
            cell [[a b] [b a]]]
        [cell dark?]))))

(defn- function-modules
  "Map of `[x y]` to dark? for every module outside the data area of a `version` symbol."
  [version size]
  (let [timing (for [i (range size) cell [[6 i] [i 6]]] [cell (even? i)])
        finders (for [[cx cy] [[3 3] [(- size 4) 3] [3 (- size 4)]]
                      dy (range -4 5) dx (range -4 5)
                      :let [x (+ cx dx) y (+ cy dy)]
                      :when (and (< -1 x size) (< -1 y size))]
                  [[x y] (not (#{2 4} (max (abs dx) (abs dy))))])
        centers (alignment-positions version)
        last-i (dec (count centers))
        aligns (for [i (range (count centers)) j (range (count centers))
                     :when (not (#{[0 0] [0 last-i] [last-i 0]} [i j]))
                     dy (range -2 3) dx (range -2 3)]
                 [[(+ (centers i) dx) (+ (centers j) dy)] (not= 1 (max (abs dx) (abs dy)))])]
    (into {} (concat timing finders aligns (format-cells size 0) (version-cells version size)))))

(defn- data-cells
  "Map of `[x y]` to dark? that places `bits` in the zigzag order, light after they run out."
  [size function bits]
  (let [cells (for [right (concat (range (dec size) 7 -2) [5 3 1])
                    vert (range size)
                    j [0 1]
                    :let [x (- right j)
                          y (if (zero? (bit-and (inc right) 2)) (- size 1 vert) vert)]
                    :when (not (contains? function [x y]))]
                [x y])]
    (zipmap cells (concat bits (repeat false)))))

(def ^:private masks
  [(fn [x y] (even? (+ x y)))
   (fn [_ y] (even? y))
   (fn [x _] (zero? (mod x 3)))
   (fn [x y] (zero? (mod (+ x y) 3)))
   (fn [x y] (even? (+ (quot x 3) (quot y 2))))
   (fn [x y] (zero? (+ (mod (* x y) 2) (mod (* x y) 3))))
   (fn [x y] (even? (+ (mod (* x y) 2) (mod (* x y) 3))))
   (fn [x y] (even? (+ (mod (+ x y) 2) (mod (* x y) 3))))])

(defn- masked [size function data mask]
  (let [flip? (masks mask)
        modules (merge function
                       (into {} (map (fn [[[x y] dark?]] [[x y] (not= dark? (flip? x y))])) data)
                       (into {} (format-cells size mask)))]
    (mapv (fn [y] (mapv #(modules [% y]) (range size))) (range size))))

(def ^:private finder-like [true false true true true false true false false false false])

(defn- penalty
  "The ISO/IEC 18004 mask penalty of `rows`: long runs, 2x2 blocks, finder-like runs, dark balance."
  [rows]
  (let [lines (concat rows (apply mapv vector rows))
        runs (for [line lines run (partition-by identity line) :when (>= (count run) 5)]
               (- (count run) 2))
        squares (for [[a b] (partition 2 1 rows)
                      [p q] (map vector (partition 2 1 a) (partition 2 1 b))
                      :when (apply = (concat p q))]
                  3)
        finders (for [line lines
                      window (partition 11 1 line)
                      :when (or (= window finder-like) (= window (rseq finder-like)))]
                  40)
        total (* (count rows) (count rows))
        dark (count (filter true? (apply concat rows)))]
    (+ (reduce + runs) (reduce + squares) (reduce + finders)
       (* 10 (quot (abs (- (* 20 dark) (* 10 total))) total)))))

(defn encode
  "The QR code of `text`, as rows of booleans, true for a dark module.
  Throw ex-info when `text` does not fit in a version 40 symbol."
  [^String text]
  (let [bs (map #(bit-and % 0xFF) (.getBytes text "UTF-8"))
        version (or (first (filter #(<= (+ 4 (char-count-bits %) (* 8 (count bs))) (* 8 (data-codewords %)))
                                   (range 1 41)))
                    (throw (ex-info "Text too long for a QR code" {:bytes (count bs)})))
        size (+ 17 (* 4 version))
        function (function-modules version size)
        codewords (with-ecc (data-bytes bs version) version)
        data (data-cells size function (mapcat #(map odd? (bits % 8)) codewords))]
    (apply min-key penalty (map #(masked size function data %) (range 8)))))

(def ^:private black-on-white
  "Explicit 24-bit black text on a white background. Indexed colours would follow the
  terminal's theme, and some light themes map black and white to the same colour."
  "\033[38;2;0;0;0;48;2;255;255;255m")

(defn render
  "Draw `rows` from [[encode]] in black on white with half blocks, two rows to a line, inside a 4-module border."
  [rows]
  (let [border (repeat 4 false)
        width (+ 8 (count rows))
        blank (repeat width false)
        padded (concat (repeat 4 blank)
                       (map #(concat border % border) rows)
                       (repeat 5 blank))]
    (str/join "\n" (for [[top bottom] (partition 2 padded)]
                     (str black-on-white
                          (apply str (map (fn [t b] (cond (and t b) \█ t \▀ b \▄ :else \space)) top bottom))
                          "\033[0m")))))
