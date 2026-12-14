#!/usr/bin/env bb
;; cljtop — live process monitor with full project dirs and clean JVM/Clojure entrypoints.

(require '[babashka.deps :as deps]
         '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(when (str/blank? (System/getenv "OPENTUI_LIB_PATH"))
  (when-let [tower (fs/which "tower")]
    (when-let [lib (second (re-find #"OPENTUI_LIB_PATH='([^']+)'" (slurp (str tower))))]
      (apply p/exec {:extra-env {"OPENTUI_LIB_PATH" lib}}
             "bb" *file* *command-line-args*))))

(deps/add-deps
 '{:deps
   {ol/tendril {:git/url   "https://git.outskirtslabs.com/ol/bramble.git"
                :git/sha   "9caf8d781b880c148159d813bffd4cd0ab765be5"
                :deps/root "libs/tendril"}
    ol/bramble {:git/url   "https://git.outskirtslabs.com/ol/bramble.git"
                :git/sha   "9caf8d781b880c148159d813bffd4cd0ab765be5"
                :deps/root "libs/bramble"}
    ol/briar   {:git/url   "https://git.outskirtslabs.com/ol/bramble.git"
                :git/sha   "9caf8d781b880c148159d813bffd4cd0ab765be5"
                :deps/root "libs/briar"}}})

(ns cljtop
  (:require
   [babashka.fs :as fs]
   [clojure.string :as str]
   [ol.briar :as briar]
   [ol.briar.theme :as theme]
   [ol.tendril.cell :as cell])
  (:import
   [java.nio.file Files Paths]))

;; System & /proc sampling

(def ^:private home-dir (System/getProperty "user.home"))
(def ^:private my-user (System/getProperty "user.name"))
(def ^:private page-bytes 4096)
(def ^:private clk-tck 100.0)

(def ^:private uid->user
  (delay
    (try
      (into {}
            (for [line (str/split-lines (slurp "/etc/passwd"))
                  :let [parts (str/split line #":")]
                  :when (>= (count parts) 3)]
              [(parse-long (nth parts 2)) (first parts)]))
      (catch Exception _ {}))))

(defn- read-proc-str [path]
  (String. (Files/readAllBytes (Paths/get path (into-array String []))) "UTF-8"))

(defn- read-meminfo []
  (try
    (let [m (into {}
                  (for [line (str/split-lines (read-proc-str "/proc/meminfo"))
                        :let [[_ k v] (re-find #"^(\w+):\s+(\d+)" line)]
                        :when k]
                    [k (* 1024 (parse-long v))]))
          total     (get m "MemTotal" 1)
          avail     (get m "MemAvailable" 0)
          swap-tot  (get m "SwapTotal" 0)
          swap-free (get m "SwapFree" 0)]
      {:mem-total  total
       :mem-used   (max 0 (- total avail))
       :swap-total swap-tot
       :swap-used  (max 0 (- swap-tot swap-free))})
    (catch Exception _
      {:mem-total 1 :mem-used 0 :swap-total 0 :swap-used 0})))

(defn- read-loadavg []
  (try
    (str/join " " (take 3 (str/split (str/trim (read-proc-str "/proc/loadavg")) #"\s+")))
    (catch Exception _ "?")))

(defn- read-cmdline [pid]
  (try
    (let [s (read-proc-str (str "/proc/" pid "/cmdline"))]
      (if (str/blank? s)
        []
        (vec (remove str/blank? (str/split s #"\u0000")))))
    (catch Exception _ [])))

(defn- read-cwd [pid]
  (try
    (str (Files/readSymbolicLink (Paths/get (str "/proc/" pid "/cwd") (into-array String []))))
    (catch Exception _ nil)))

(defn- read-uid [pid]
  (try
    (some (fn [line]
            (when (str/starts-with? line "Uid:")
              (some-> (second (str/split line #"\s+")) parse-long)))
          (str/split-lines (read-proc-str (str "/proc/" pid "/status"))))
    (catch Exception _ nil)))

(defn- read-stat [pid]
  (try
    (let [s      (read-proc-str (str "/proc/" pid "/stat"))
          l      (str/index-of s "(")
          r      (str/last-index-of s ")")]
      (when (and l r (< l r))
        (let [comm   (subs s (inc l) r)
              fields (str/split (str/trim (subs s (inc r))) #"\s+")]
          ;; fields[0] = state (field 3), [1] = ppid (4), [11] = utime (14), [12] = stime (15), [21] = rss (24)
          (when (>= (count fields) 22)
            {:comm  comm
             :state (nth fields 0)
             :ppid  (parse-long (nth fields 1))
             :ticks (+ (parse-long (nth fields 11)) (parse-long (nth fields 12)))
             :rss   (* page-bytes (parse-long (nth fields 21)))}))))
    (catch Exception _ nil)))

;; Smart JVM / Clojure / Nix command formatting

(def ^:private jvm-flags-with-arg
  #{"-cp" "-classpath" "--class-path" "-p" "--module-path" "-m" "--module"
    "--add-modules" "--add-opens" "--add-exports" "--add-reads" "--patch-module"
    "--upgrade-module-path" "--limit-modules" "-splash" "-agentlib" "-agentpath"})

(defn- strip-nix-bin [s]
  (if-let [[_ prog] (re-find #"^/nix/store/[^/]+/bin/(.+)$" s)]
    prog
    (if-let [[_ pkg rest-path] (re-find #"^/nix/store/[a-z0-9]{32}-([^/]+)/(.+)$" s)]
      (str pkg "/" (last (str/split rest-path #"/")))
      s)))

(defn- shorten-class [cls]
  (cond
    (= cls "clojure.main") "clj"
    (str/includes? cls ".") (let [parts (str/split cls #"\.")]
                              (if (> (count parts) 2)
                                (last parts)
                                cls))
    :else cls))

(defn- parse-java-argv [argv]
  (let [args (rest argv)]
    (loop [xs args, xmx nil, cp-count 0]
      (if (empty? xs)
        {:kind :jvm :xmx xmx :cp-count cp-count :summary "java"}
        (let [a (first xs)]
          (cond
            (str/starts-with? a "-Xmx")
            (recur (rest xs) (subs a 4) cp-count)

            (= a "-jar")
            (let [jar  (or (second xs) "")
                  tail (drop 2 xs)]
              {:kind     :jvm
               :xmx      xmx
               :cp-count cp-count
               :summary  (str/trim (str "jar " (fs/file-name jar)
                                        (when (seq tail) (str " " (str/join " " tail)))))})

            (or (= a "-cp") (= a "-classpath") (= a "--class-path"))
            (let [cp-val (or (second xs) "")
                  n      (count (str/split cp-val #":"))]
              (recur (drop 2 xs) xmx (+ cp-count n)))

            (jvm-flags-with-arg a)
            (recur (drop 2 xs) xmx cp-count)

            (or (str/starts-with? a "-") (str/starts-with? a "@"))
            (recur (rest xs) xmx cp-count)

            :else
            (let [main-cls (shorten-class a)
                  tail     (rest xs)
                  ;; Collapse long kotlin/gradle classpath args in program args too
                  clean-tail (loop [ts tail, out []]
                               (if (empty? ts)
                                 out
                                 (let [t (first ts)]
                                   (if (and (re-find #"Classpath$" t) (second ts))
                                     (recur (drop 2 ts) (conj out t "<cp>"))
                                     (recur (rest ts) (conj out t))))))]
              {:kind     :jvm
               :xmx      xmx
               :cp-count cp-count
               :summary  (str/trim (str main-cls
                                        (when (seq clean-tail)
                                          (str " " (str/join " " clean-tail)))))})))))))

(defn- collapse-raw-cmdline [argv]
  (loop [xs argv, out []]
    (if (empty? xs)
      (str/join " " out)
      (let [a (first xs)]
        (if (and (#{"-cp" "-classpath" "--class-path"} a) (second xs))
          (let [n (count (str/split (second xs) #":"))]
            (recur (drop 2 xs) (conj out a (str "<" n " classpath entries>"))))
          (recur (rest xs) (conj out a)))))))

(defn- parse-process-cmd [comm argv]
  (if (empty? argv)
    {:kind :other :summary (str "[" comm "]") :raw (str "[" comm "]")}
    (let [exe (fs/file-name (first argv))]
      (cond
        (= exe "java")
        (assoc (parse-java-argv argv) :raw (collapse-raw-cmdline argv))

        (= exe "clojure-lsp")
        {:kind    :clj
         :summary (str/join " " (cons "clojure-lsp" (rest argv)))
         :raw     (str/join " " argv)}

        (#{"bb" "babashka"} exe)
        {:kind    :clj
         :summary (str/join " " (cons exe (map strip-nix-bin (rest argv))))
         :raw     (str/join " " argv)}

        :else
        {:kind    :other
         :summary (str/join " " (cons (strip-nix-bin (first argv))
                                      (map strip-nix-bin (rest argv))))
         :raw     (str/join " " argv)}))))

(defn- short-dir [cwd user]
  (if-not cwd
    (if user (str "user:" user) "—")
    (let [s (if (str/starts-with? cwd home-dir)
              (str "~" (subs cwd (count home-dir)))
              cwd)]
      (cond
        (str/starts-with? s "~/.config/t3/worktrees/")
        (let [rel   (subs s (count "~/.config/t3/worktrees/"))
              parts (str/split rel #"/")]
          (if (>= (count parts) 2)
            (let [[proj wt & more] parts
                  short-wt (if (> (count wt) 14) (subs wt 0 11) wt)]
              (str "t3:" proj "/" short-wt (when (seq more) (str "/" (str/join "/" more)))))
            (str "t3:" rel)))

        (str/starts-with? s "~/src/git.outskirtslabs.com/")
        (str "ol:" (subs s (count "~/src/git.outskirtslabs.com/")))

        (str/starts-with? s "~/src/github.com/")
        (str "gh:" (subs s (count "~/src/github.com/")))

        (re-find #"^~/src/[^/]+\.[^/]+/" s)
        (str/replace s #"^~/src/[^/]+\.[^/]+/" "src:")

        :else s))))

(defn sample-snapshot [prev-ticks prev-ns]
  (let [now-ns   (System/nanoTime)
        dt-s     (when prev-ns (max 0.05 (/ (- now-ns prev-ns) 1e9)))
        mem      (read-meminfo)
        mem-tot  (double (max 1 (:mem-total mem)))
        loadavg  (read-loadavg)
        proc-dir (java.io.File. "/proc")
        pids     (keep #(when (re-matches #"\d+" (.getName ^java.io.File %))
                          (parse-long (.getName ^java.io.File %)))
                       (.listFiles proc-dir))
        users    @uid->user
        procs    (volatile! [])
        ticks    (volatile! {})]
    (doseq [pid pids]
      (when-let [st (read-stat pid)]
        (let [t    (:ticks st)
              prev (get prev-ticks pid)
              cpu  (if (and dt-s prev (>= t prev))
                     (* 100.0 (/ (- t prev) (* clk-tck dt-s)))
                     0.0)
              rss  (:rss st)]
          (vswap! ticks assoc pid t)
          ;; Skip tiny idle kernel/system processes (< 5 MB and < 0.5% CPU) unless JVM/Clojure
          (when (or (>= rss (* 5 1024 1024)) (>= cpu 0.5) (#{"java" "clojure-lsp" "bb"} (:comm st)))
            (let [argv (read-cmdline pid)
                  cwd  (read-cwd pid)
                  uid  (read-uid pid)
                  user (get users uid (str (or uid "?")))
                  cmd  (parse-process-cmd (:comm st) argv)]
              (vswap! procs conj
                      {:pid       pid
                       :ppid      (:ppid st)
                       :user      user
                       :comm      (:comm st)
                       :cpu       cpu
                       :rss       rss
                       :mem-pct   (* 100.0 (/ rss mem-tot))
                       :cwd       cwd
                       :short-dir (short-dir cwd user)
                       :kind      (:kind cmd)
                       :xmx       (:xmx cmd)
                       :summary   (:summary cmd)
                       :raw       (:raw cmd)}))))))
    {:mem      mem
     :loadavg  loadavg
     :procs    @procs
     :ticks    @ticks
     :at-ns    now-ns}))

;; Formatting helpers

(defn- fmt-bytes [b]
  (let [gb (/ b (* 1024.0 1024.0 1024.0))
        mb (/ b (* 1024.0 1024.0))]
    (cond
      (>= gb 10.0) (format "%4.1fG" gb)
      (>= gb 1.0)  (format "%4.2fG" gb)
      :else        (format "%4.0fM" mb))))

(defn- clean [text]
  (-> (str text)
      (str/replace #"[\x00-\x1f\x7f-\x9f]" " ")))

(defn- trunc [text w]
  (let [s (clean text)]
    (cond
      (<= w 0) ""
      (<= (cell/cell-len s) w) s
      (= w 1) "…"
      :else (str (str/trimr (cell/set-cell-size s (dec w))) "…"))))

(defn- field-l [text w]
  (if (<= w 0) "" (cell/set-cell-size (trunc text w) w)))

(defn- field-r [text w]
  (let [s   (trunc text w)
        pad (max 0 (- w (cell/cell-len s)))]
    (str (apply str (repeat pad " ")) s)))

;; Filtering & sorting

(def ^:private filters [:all :jvm :mine])
(def ^:private filter-labels {:all "all" :jvm "jvm+clj" :mine my-user})

(defn- visible-procs [{:keys [procs filter-mode sort-by]}]
  (let [kept (case filter-mode
               :jvm  (filter #(#{:jvm :clj} (:kind %)) procs)
               :mine (filter #(= my-user (:user %)) procs)
               procs)
        cmp  (case sort-by
               :cpu (fn [a b] (compare [(:cpu b) (:rss b) (:pid a)] [(:cpu a) (:rss a) (:pid b)]))
               :dir (fn [a b] (compare [(:short-dir a) (:rss b) (:pid a)] [(:short-dir b) (:rss a) (:pid b)]))
               (fn [a b] (compare [(:rss b) (:cpu b) (:pid a)] [(:rss a) (:cpu a) (:pid b)])))]
    (vec (sort cmp kept))))

(defn- selected-entry [rows sel-pid]
  (when (seq rows)
    (let [idx (or (first (keep-indexed (fn [i r] (when (= sel-pid (:pid r)) i)) rows)) 0)]
      [(nth rows idx) idx])))

;; Briar view

(defn- palette [th]
  (let [th (or th theme/terminal)]
    {:fg      (:foreground th)
     :dim     (:muted-foreground th)
     :faint   (:border th)
     :ok      [72 213 151]
     :warn    (:warning th)
     :bad     (:destructive th)
     :info    (:primary th)
     :accent  (:accent th)
     :surface (:surface th)}))

(defn- top-bar [pal {:keys [mem loadavg filter-mode sort-by paused?]} rows w]
  (let [ram  (str (str/trim (fmt-bytes (:mem-used mem))) "/" (str/trim (fmt-bytes (:mem-total mem))))
        swp  (str (str/trim (fmt-bytes (:swap-used mem))) "/" (str/trim (fmt-bytes (:swap-total mem))))
        left (str " cljtop  RAM " ram "  SWP " swp "  load " loadavg)
        right (str (count rows) " procs · filter:" (filter-labels filter-mode)
                   " · sort:" (name sort-by)
                   (when paused? " · PAUSED") " ")
        gap  (max 1 (- w (cell/cell-len left) (cell/cell-len right)))]
    [:text {:height 1 :shrink 0 :wrap :none :style {:bg (:surface pal) :fg (:fg pal)}}
     [:text {:style {:fg (:info pal) :bold true}} " cljtop"]
     [:text {:style {:fg (:fg pal)}} (str "  RAM " ram)]
     [:text {:style {:fg (if (pos? (:swap-used mem)) (:warn pal) (:dim pal))}} (str "  SWP " swp)]
     [:text {:style {:fg (:dim pal)}} (str "  load " loadavg (apply str (repeat gap " ")))]
     [:text {:style {:fg (:accent pal)}} right]]))

(defn- proc-row [pal row selected? dir-w cmd-w]
  (let [bg      (when selected? (:surface pal))
        other?  (not= my-user (:user row))
        cpu-fg  (cond
                  (>= (:cpu row) 100.0) (:bad pal)
                  (>= (:cpu row) 25.0)  (:warn pal)
                  other?                (:dim pal)
                  :else                 (:fg pal))
        mem-fg  (cond
                  (>= (:mem-pct row) 10.0) (:bad pal)
                  (>= (:mem-pct row) 4.0)  (:warn pal)
                  other?                   (:dim pal)
                  :else                    (:fg pal))
        dir-fg  (cond
                  (or (= "—" (:short-dir row))
                      (str/starts-with? (:short-dir row) "user:")) (:faint pal)
                  (str/starts-with? (:short-dir row) "t3:") (:info pal)
                  (str/starts-with? (:short-dir row) "ol:") (:ok pal)
                  other? (:dim pal)
                  :else (:fg pal))
        cmd-fg  (cond
                  (#{:jvm :clj} (:kind row)) (:fg pal)
                  other? (:dim pal)
                  :else (:dim pal))
        st      (fn [fg & [bold?]] (cond-> {:fg fg} bg (assoc :bg bg) bold? (assoc :bold true)))]
    [:text {:height 1 :shrink 0 :wrap :none :style (cond-> {} bg (assoc :bg bg))}
     [:text {:style (st (if selected? (:info pal) (:faint pal)) selected?)} (if selected? "▸" " ")]
     [:text {:style (st (:dim pal))} (str (field-r (str (:pid row)) 7) " ")]
     [:text {:style (st cpu-fg (>= (:cpu row) 100.0))} (str (field-r (format "%.1f" (:cpu row)) 6) " ")]
     [:text {:style (st mem-fg (>= (:mem-pct row) 10.0))} (str (field-r (fmt-bytes (:rss row)) 5) " ")]
     [:text {:style (st mem-fg)} (str (field-r (format "%.1f%%" (:mem-pct row)) 5) "  ")]
     [:text {:style (st dir-fg selected?)} (str (field-l (:short-dir row) dir-w) "  ")]
     [:text {:style (st cmd-fg selected?)} (field-l (:summary row) cmd-w)]]))

(defn- table-sized [pal rows sel-pid {:keys [max-width max-height]}]
  (let [w       (max 40 max-width)
        h       (max 2 max-height)
        fixed-w (+ 1 8 7 6 7 2)
        rem-w   (max 20 (- w fixed-w))
        dir-w   (max 16 (min 46 (long (* 0.42 rem-w))))
        cmd-w   (max 10 (- rem-w dir-w))
        [_ idx] (selected-entry rows sel-pid)
        idx     (or idx 0)
        body-h  (max 1 (dec h))
        start   (max 0 (min (- idx (quot body-h 2)) (max 0 (- (count rows) body-h))))
        slice   (subvec rows start (min (count rows) (+ start body-h)))
        hdr     (str " " (field-r "PID" 7) " " (field-r "CPU%" 6) " "
                     (field-r "RSS" 5) " " (field-r "MEM%" 5) "  "
                     (field-l "DIR" dir-w) "  " (field-l "COMMAND" cmd-w))]
    (into [:vstack {:grow 1}
           [:text {:height 1 :shrink 0 :wrap :none :style {:fg (:dim pal) :bold true}} hdr]]
          (if (empty? slice)
            [[:text {:style {:fg (:dim pal)}} "  (no matching processes)"]]
            (map #(proc-row pal % (= (:pid %) sel-pid) dir-w cmd-w) slice)))))

(defn- detail-panel [pal row]
  (when row
    [:box {:shrink      0
           :border      {:all :rounded :fg (:info pal)}
           :title       (str "PID " (:pid row) " · " (:comm row) " (" (:user row) ")")
           :title-align :left
           :title-fg    (:info pal)
           :padding     {:left 1 :right 1}}
     [:vstack {:main-axis-size :min}
      [:text {:wrap :word}
       [:text {:style {:fg (:dim pal)}} "dir:  "]
       [:text {:style {:fg (:info pal) :bold true}} (or (:cwd row) "(unreadable — owned by another user)")]]
      [:text {:wrap :none :style {:fg (:dim pal)}}
       (str "rss:  " (str/trim (fmt-bytes (:rss row)))
            " (" (format "%.1f%%" (:mem-pct row)) ")"
            " · cpu: " (format "%.1f%%" (:cpu row))
            " · ppid: " (:ppid row)
            (when (:xmx row) (str " · -Xmx" (:xmx row))))]
      [:text {:wrap :word}
       [:text {:style {:fg (:dim pal)}} "cmd:  "]
       [:text {:style {:fg (:fg pal) :bold true}} (clean (:summary row))]]
      [:text {:wrap :word :style {:fg (:dim pal)}}
       (str "raw:  " (trunc (:raw row) 360))]]]))

(defn- footer [pal w]
  [:vstack {:height 2 :shrink 0}
   [:text {:height 1 :shrink 0 :wrap :none :style {:fg (:faint pal)}} (apply str (repeat w "─"))]
   [:text {:height 1 :shrink 0 :wrap :none :style {:fg (:dim pal)}}
    " q quit · j/k move · enter detail · m mem · c cpu · d dir · f filter · space pause · r refresh"]])

(defn- build-root [db {:keys [max-width]}]
  (let [w        (max 40 max-width)
        pal      (palette (:theme db))
        rows     (visible-procs db)
        [sel _]  (selected-entry rows (:sel-pid db))
        sel-pid  (:pid sel)]
    [:vstack {:grow 1}
     (top-bar pal db rows w)
     [:sized {:grow 1 :build #'table-sized :args [pal rows sel-pid]}]
     (when (:detail? db) (detail-panel pal sel))
     (footer pal w)]))

(defn view [db]
  [:sized {:grow 1 :build #'build-root :args [db]}])

;; Briar state machine

(defn- move-sel [db delta]
  (let [rows    (visible-procs db)
        [_ idx] (selected-entry rows (:sel-pid db))]
    (if (empty? rows)
      db
      (let [next-idx (max 0 (min (dec (count rows)) (+ (or idx 0) delta)))]
        (assoc db :sel-pid (:pid (nth rows next-idx)))))))

(defn- apply-sample [db snap]
  (let [next-db (merge db (select-keys snap [:mem :loadavg :procs :ticks :at-ns]))
        rows    (visible-procs next-db)
        [sel _] (selected-entry rows (:sel-pid next-db))]
    (assoc next-db :sel-pid (:pid sel))))

(defn handle [db [kind & args]]
  (case kind
    :tick
    (let [db' (if (:paused? db)
                db
                (apply-sample db (sample-snapshot (:ticks db) (:at-ns db))))]
      (briar/with-fx db' [:briar/after 1000 [:tick] {:key :tick}]))

    :refresh
    (apply-sample db (sample-snapshot (:ticks db) (:at-ns db)))

    :move
    (move-sel db (first args))

    :sort
    (assoc db :sort-by (first args))

    :cycle-filter
    (let [idx (.indexOf filters (:filter-mode db))
          nxt (nth filters (mod (inc idx) (count filters)))]
      (assoc db :filter-mode nxt))

    :toggle-detail
    (update db :detail? not)

    :close-detail
    (assoc db :detail? false)

    :toggle-pause
    (update db :paused? not)

    :terminal-colors
    (let [{:keys [background foreground palette]} (first args)]
      (if (and background foreground)
        (assoc db :theme (theme/adaptive background foreground palette))
        db))

    :quit
    (briar/with-fx db [:briar/quit])

    db))

(def keymaps
  {:global {"q"           [:quit]
            "C-c"         [:quit]
            "j"           [:move 1]
            "<down>"      [:move 1]
            "k"           [:move -1]
            "<up>"        [:move -1]
            "<page-down>" [:move 10]
            "<page-up>"   [:move -10]
            "m"           [:sort :mem]
            "c"           [:sort :cpu]
            "d"           [:sort :dir]
            "f"           [:cycle-filter]
            "RET"         [:toggle-detail]
            "ESC"         [:close-detail]
            "SPC"         [:toggle-pause]
            "r"           [:refresh]}})

(defn- print-once []
  (let [s1   (sample-snapshot {} nil)
        _    (Thread/sleep 350)
        s2   (sample-snapshot (:ticks s1) (:at-ns s1))
        rows (visible-procs {:procs (:procs s2) :filter-mode :all :sort-by :mem})]
    (printf "%7s %6s %5s %5s  %-38s  %s%n" "PID" "CPU%" "RSS" "MEM%" "DIR" "COMMAND")
    (doseq [r (take 25 rows)]
      (printf "%7d %6.1f %5s %4.1f%%  %-38s  %s%n"
              (:pid r) (:cpu r) (fmt-bytes (:rss r)) (:mem-pct r)
              (trunc (:short-dir r) 38) (trunc (:summary r) 70)))))

(defn -main [& args]
  (if (some #{"--once"} args)
    (print-once)
    (let [snap (sample-snapshot {} nil)
          init (-> {:filter-mode :all
                    :sort-by     :mem
                    :detail?     false
                    :paused?     false
                    :sel-pid     nil
                    :theme       theme/terminal}
                   (apply-sample snap))]
      (briar/run-app
       {:init               (briar/with-fx init [:briar/after 400 [:tick] {:key :tick}])
        :view               view
        :handle             handle
        :theme              (fn [db] (:theme db))
        :on-terminal-colors [:terminal-colors]
        :keymaps            keymaps}))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
