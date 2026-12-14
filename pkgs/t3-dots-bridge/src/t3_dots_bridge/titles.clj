(ns t3-dots-bridge.titles
  "Run titles and one-line summaries, written by a model through a headless `pi` call.

  Each call runs pi once, ephemeral (`--no-session`), with no tools, MCP, extensions, skills or
  context files, from an empty working directory, and reads the answer from its stdout. The calls
  run one at a time on a thread of their own, so a slow model never holds up T3 or the phone."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.string :as str]))

(def defaults
  "The `:titles` config the bridge uses where the config leaves a key out."
  {:command "pi" :provider "cliproxy" :model "claude-haiku-5-5" :timeout-seconds 60})

(def max-title 120)
(def max-summary 240)

(def ^:private max-prompt-text
  "The most characters of the user's message and of the agent's answer the model reads."
  2000)

(def ^:private max-prompt-steps 20)

(def ^:private system-prompt
  (str "You name the runs of a coding agent for an activity list on a phone. Reply with exactly two lines "
       "and nothing else. Line 1: a title of at most 8 words saying what the user asked for, in sentence case, "
       "without a trailing period. Line 2: one sentence of at most 25 words saying what the agent did and how "
       "it ended. Never use emoji."))

(defn- cut [^String s n]
  (when s
    (let [s (str/trim s)]
      (if (<= (count s) n) s (str (str/trim (subs s 0 (dec n))) "…")))))

(defn- prompt
  "The text the model reads about run `run`: what the user asked, how it ended, its steps and the
  agent's answer."
  [{:keys [prompt answer status]} step-titles]
  (str "The user asked:\n" (cut (str prompt) max-prompt-text) "\n\n"
       "The run " (case status "completed" "completed" "failed" "failed" "stopped" "was stopped" "ended") "."
       (when (seq step-titles)
         (str " Its steps:\n" (str/join "\n" (map #(str "- " %) (take max-prompt-steps step-titles)))))
       (when-not (str/blank? answer)
         (str "\n\nThe agent answered:\n" (cut answer max-prompt-text)))))

(defn- command [{:keys [command provider model]}]
  [command "-p" "--no-session" "--provider" provider "--model" model "--thinking" "off"
   "--system-prompt" system-prompt
   "--no-tools" "--no-mcp" "--no-extensions" "--no-skills" "--no-prompt-templates"
   "--no-context-files" "--no-themes" "--no-approve" "--offline"])

(defn- strip-markdown [s]
  (-> s (str/replace #"^\s*(#+|[-*]|\d+\.|Title:|Summary:)\s*" "") (str/replace #"^\*\*(.*)\*\*$" "$1")
      (str/replace #"^\"(.*)\"$" "$1") str/trim))

(defn- parse
  "Return `{:title :summary}` from the model's answer `out`, or nil when it has no title."
  [out]
  (let [[title summary] (->> (str/split-lines (str out)) (map strip-markdown) (remove str/blank?))]
    (when title
      {:title (cut (str/replace title #"\.$" "") max-title)
       :summary (some-> summary (cut max-summary))})))

(defn generate
  "Ask the model for the title and summary of `run` (`:prompt`, `:answer`, `:status`) with
  `step-titles`. Return `{:title :summary}`, or throw ex-info when pi fails, prints no title or runs
  past `:timeout-seconds` of `config`. `dir` is the empty directory pi runs in."
  [config dir run step-titles]
  (let [{:keys [timeout-seconds] :as config} (merge defaults config)
        p (apply process/process {:in (prompt run step-titles) :out :string :err :string :dir (str dir)
                                  :shutdown process/destroy-tree}
                 (command config))
        {:keys [exit out err] :as result} (deref p (* 1000 timeout-seconds) ::timeout)]
    (cond
      (= ::timeout result) (do (process/destroy-tree p)
                               (throw (ex-info (str "pi gave no answer within " timeout-seconds " s") {})))
      (not (zero? exit)) (throw (ex-info (str "pi exited " exit ": " (cut (str err) 200)) {}))
      :else (or (parse out) (throw (ex-info "pi printed no title" {}))))))

(defn fallback
  "Return the title and summary of `run` when the model gives none: the first line of the user's
  message, and the first line of the agent's answer."
  [{:keys [prompt answer]}]
  (let [line #(some->> (str/split-lines (str %)) (map str/trim) (remove str/blank?) first)]
    {:title (cut (line prompt) max-title) :summary (cut (line answer) max-summary)}))

(defn- take-newest!
  "Remove the newest run from `waiting`, a sorted set of `[ordinal id]`, and return its id, or nil."
  [waiting]
  (let [[old] (swap-vals! waiting #(if (seq %) (disj % (first %)) %))]
    (second (first old))))

(defn start!
  "Start the title worker. `job` is called with each run id handed to [[title!]], newest first by
  `ordinal`, one at a time on the worker's thread. Return the worker; stop it with [[stop!]]."
  [job log]
  (let [waiting (atom (sorted-set-by (fn [[a x] [b y]] (compare [b y] [a x]))))
        running (atom true)]
    {:waiting waiting :running running
     :thread (future
               (while @running
                 (if-let [id (take-newest! waiting)]
                   (try (job id)
                        (catch Exception e (log "Titling run" id "failed:" (ex-message e))))
                   (Thread/sleep 250))))}))

(defn title!
  "Hand run `id`, the `ordinal`th of its thread, to the worker, unless it waits there already."
  [{:keys [waiting]} id ordinal]
  (swap! waiting conj [(or ordinal 0) id]))

(defn stop!
  "Stop the worker once its current call ends."
  [{:keys [running thread]}]
  (reset! running false)
  (deref thread 5000 nil))

(defn work-dir!
  "Return the empty directory pi runs in, `pi` under `state-dir`, created with mode 0700."
  [state-dir]
  (let [dir (fs/path state-dir "pi")]
    (fs/create-dirs dir {:posix-file-permissions "rwx------"})
    dir))
