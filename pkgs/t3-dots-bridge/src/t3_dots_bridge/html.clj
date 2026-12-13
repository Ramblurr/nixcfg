(ns t3-dots-bridge.html
  "Rendered HTML: the page the phone gets for an agent's HTML, and what the
  agent is told about the kit and the phone's viewport.

  The kit, `tokens.css` beside this file, goes into every stored page, so the
  page the phone fetches is whole and the app loads nothing else for it."
  (:require [clojure.java.io :as io]))

(def max-bytes
  "The most HTML an agent may render, in bytes, before the bridge adds the kit."
  (* 256 1024))

(def max-title 200)

(def kit-path
  "The path of the kit, for agents to inline in their previews."
  (.getPath (io/resource "t3_dots_bridge/tokens.css")))

(def ^:private head
  (str "<meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
       "<style id=\"mycroft-kit\">\n" (slurp (io/resource "t3_dots_bridge/tokens.css")) "</style>"))

(defn page
  "Return the page the phone gets for the agent's `html`, a whole page or a
  fragment: in standards mode, with the charset, the viewport and the kit first
  in its head, before the agent's own styles."
  [html]
  (let [html (if (re-find #"(?i)^\s*<!doctype" html) html (str "<!doctype html>" html))
        at (some #(let [m (re-matcher % html)] (when (.find m) (.end m)))
                 [#"(?i)<head\b[^>]*>" #"(?i)<html\b[^>]*>" #"(?i)<!doctype[^>]*>"])]
    (str (subs html 0 at) head (subs html at))))

(def ^:private default-width 383)

(defn viewport-text
  "Describe the phone's `viewport` from its latest hello, or nil, to an agent."
  [{:keys [width height density appearance]}]
  (if width
    (str "Phone viewport: " width " x " height " CSS px, density " density ", " appearance " mode. "
         "Your HTML gets the full " width " px width; " height " px is what the chat shows at once.")
    (str "The phone has not reported its viewport yet: assume a frame " default-width " CSS px wide.")))
