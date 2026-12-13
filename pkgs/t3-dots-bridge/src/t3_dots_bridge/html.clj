(ns t3-dots-bridge.html
  "Rendered HTML: the page the phone gets for an agent's HTML, and what the
  agent is told about the kit and the phone's viewport.

  The kit, `tokens.css` beside this file, goes into every stored page, so the
  page the phone fetches is whole and the app loads nothing else for it."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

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

(def ^:private prologue-token
  "What a page may open with before its head's content: whitespace, a
  comment, the doctype, and the start tags of html and head."
  #"(?is)\s+|<!--(?:>|->|.*?-->)|(?<doctype><!doctype(?=[\s>])[^>]*>)|<html(?=[\s/>])[^>]*>|(?<head><head(?=[\s/>])[^>]*>)")

(defn page
  "Return the page the phone gets for the agent's `html`, a whole page or a
  fragment: in standards mode, with the charset, the viewport and the kit first
  in its head, before the agent's own styles.

  The kit goes after the page's opening tokens, through its head start tag if
  it has one, so a head tag in a later comment, script or text is left alone."
  [html]
  (let [html (cond-> html (str/starts-with? html "\uFEFF") (subs 1))
        m (re-matcher prologue-token html)
        [at doctype?] (loop [at 0 doctype? false]
                        (.region m at (count html))
                        (cond (not (.lookingAt m)) [at doctype?]
                              (.group m "head") [(.end m) doctype?]
                              :else (recur (.end m) (or doctype? (some? (.group m "doctype"))))))]
    (str (when-not doctype? "<!doctype html>") (subs html 0 at) head (subs html at))))

(def ^:private default-width 383)

(defn viewport-text
  "Describe the phone's `viewport` from its latest hello, or nil, to an agent."
  [{:keys [width height density appearance]}]
  (if width
    (str "Phone viewport: " width " x " height " CSS px, density " density ", " appearance " mode. "
         "Your HTML gets the full " width " px width; " height " px is what the chat shows at once.")
    (str "The phone has not reported its viewport yet: assume a frame " default-width " CSS px wide.")))
