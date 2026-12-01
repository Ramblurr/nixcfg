(require '[babashka.deps :as deps])
(deps/add-deps '{:deps {etaoin/etaoin {:mvn/version "1.1.43"}}})
(require '[babashka.fs :as fs]
         '[clojure.string :as str]
         '[etaoin.api :as e]
         '[taoensso.timbre :as timbre])

(timbre/set-level! :info)

(let [[page out prefix] *command-line-args*]
  (when-not (and page out)
    (binding [*out* *err*] (println "Usage: bb browser-check.bb <page.html> <screenshot-dir> [<prefix>]\nNeeds chromedriver and chromium on PATH."))
    (System/exit 2))
  (def url (str "file://" (fs/absolutize page)))
  (def out out)
  (def prefix (or prefix "")))

(fs/create-dirs out)

(def failures (atom 0))

(defn js [d s] (e/js-execute d s))

(defn check [label ok]
  (println (if ok "ok  " "FAIL") label)
  (when-not ok (swap! failures inc)))

(defn texts [d css]
  (js d (str "return [...document.querySelectorAll(" (pr-str css) ")].filter(x => x.checkVisibility()).map(x => x.textContent.trim())")))

(defn n-visible [d css] (count (texts d css)))

(defn panel [d]
  (js d "return [...document.querySelectorAll('.detail')].filter(x => x.checkVisibility()).map(x => x.getAttribute('aria-labelledby'))"))

(defn focused [d] (js d "return document.querySelector('.detail h2:focus')?.id ?? null"))

(defn press [d k]
  (js d (str "(document.activeElement || document.body).dispatchEvent(new KeyboardEvent('keydown', {key: '" k "', bubbles: true}))"))
  (e/wait d 0.2))

(defn click [d q] (e/scroll-query d q) (e/click d q) (e/wait d 0.25))

(defn shot [d label & [top?]]
  (when top? (js d "window.scrollTo(0, 0)") (e/wait d 0.2))
  (e/screenshot d (str out "/" prefix label ".png"))
  (println "shot" (str out "/" prefix label ".png")))

(defn panel-is [d id]
  (check (str "panel shows " id) (= [id] (panel d))))

(defn open-panel [d] (str "//section[@aria-labelledby='" (first (panel d)) "']"))

(defn panel-id [kind id]
  (str "d-" kind "-" (str/replace id #"[^A-Za-z0-9-]" #(format "_%x_" (.codePointAt ^String % 0)))))

(defn search [d q]
  (js d (str "const i = document.querySelector('input[type=search]'); i.value = " (pr-str q) "; i.dispatchEvent(new Event('input', {bubbles: true}))"))
  (e/wait 0.3))

(defn in-panel [d text]
  {:xpath (str (open-panel d) "//button[normalize-space(.)='" text "']")})

(e/with-chrome-headless {:size [1600 1000]} d
  (e/go d url)
  (e/wait-predicate #(js d "return document.querySelector('.cabling')?.style.display === 'none'"))
  (e/wait 1)
  (let [hosts (js d "return [...document.querySelectorAll('.hosts .unit .label')].map(x => x.textContent)")]
    (println "  hosts" hosts)
    (check "hosts tab lists every host" (= (count hosts) (n-visible d ".hosts .unit")))
    (check "panel hidden on load" (zero? (n-visible d ".panel"))))
  (check "font is embedded and loaded" (js d "return document.fonts.check('12px \"JetBrains Mono\"') && [...document.fonts].some(f => f.status === 'loaded')"))
  (let [host (js d "const us = [...document.querySelectorAll('.hosts .unit')]; const u = us.find(u => u.querySelector('.host-svcs .more') && u.querySelector('.slot')) ?? us.find(u => u.querySelector('.slot')); return u.querySelector('.label').textContent")
        unit (str "//article[.//span[@class='label' and text()='" host "']]")]
    (click d {:xpath (str unit "//button[contains(@class,'plate')]")})
    (panel-is d (panel-id "host" host))
    (check "focus moves to the panel heading" (= (panel-id "host" host) (focused d)))
    (check "selected host opens its guests" (pos? (n-visible d ".hosts .unit.selected .slot")))
    (when (pos? (js d (str "return document.evaluate(\"" unit "//li[@class='more']\", document, null, XPathResult.ORDERED_NODE_SNAPSHOT_TYPE, null).snapshotLength")))
      (let [toggle {:xpath (str unit "//div[@class='host-svcs']//li[@class='more']/button")}
            shown  #(js d (str "const r = document.evaluate(\"" unit "//div[@class='host-svcs']//li[contains(@class,'chip')]\", document, null, XPathResult.ORDERED_NODE_SNAPSHOT_TYPE, null); let n = 0; for (let i = 0; i < r.snapshotLength; i++) if (r.snapshotItem(i).checkVisibility()) n++; return n"))
            total  (parse-long (re-find #"\d+" (e/get-element-text d toggle)))]
        (check "long service list folds to 12" (= 12 (shown)))
        (click d toggle)
        (check (str "show all reveals " total) (= total (shown)))
        (check "toggle says show fewer" (str/includes? (e/get-element-text d toggle) "show fewer"))
        (click d toggle)
        (check "show fewer folds back to 12" (= 12 (shown)))))
    (shot d "hosts" :top)
    (shot d "panel-host")
    (click d {:xpath (str unit "//button[contains(@class,'fold')]")})
    (check "the fold button closes the selected host" (zero? (n-visible d ".hosts .unit.selected .body")))
    (let [on-guests (set (js d (str "return [...document.evaluate(\"" unit "\", document, null, XPathResult.FIRST_ORDERED_NODE_TYPE, null).singleNodeValue.querySelectorAll('.slot .chip')].map(c => c.textContent.trim())")))
          direct    (first (remove on-guests (texts d (str "section[aria-labelledby='" (panel-id "host" host) "'] .svcs button"))))]
      (when direct
        (click d (in-panel d direct))
        (check (str "selecting " direct ", which no guest of " host " runs, opens " host) (js d (str "return document.evaluate(\"" unit "//div[@class='body']\", document, null, XPathResult.FIRST_ORDERED_NODE_TYPE, null).singleNodeValue.checkVisibility()")))
        (click d (in-panel d host))))
    (let [runs-on #(js d (str "return document.querySelectorAll(\"section[aria-labelledby='" (panel-id "service" %) "'] tbody tr\").length"))
          svc     (last (sort-by runs-on (texts d (str "section[aria-labelledby='" (panel-id "host" host) "'] .svcs button"))))]
      (when svc
        (click d (in-panel d svc))
        (panel-is d (panel-id "service" svc))
        (check (str svc " lists " host) (some #{host} (texts d (str "section[aria-labelledby='" (panel-id "service" svc) "'] tbody th"))))
        (shot d "panel-service")
        (click d (in-panel d host))
        (panel-is d (panel-id "host" host))))
    (let [guest (js d (str "return document.evaluate(\"" unit "//div[contains(@class,'slot')]//span[@class='name']\", document, null, XPathResult.FIRST_ORDERED_NODE_TYPE, null).singleNodeValue.textContent"))]
      (click d {:xpath (str unit "//div[contains(@class,'slot')]//button[.//span[@class='name' and text()='" guest "']]")})
      (panel-is d (panel-id "guest" guest))
      (check "guest slot marked selected" (= 1 (n-visible d ".slot.selected")))
      (click d (in-panel d host))
      (panel-is d (panel-id "host" host))))
  (press d "Escape")
  (check "Escape closes the panel" (zero? (n-visible d ".panel")))
  (let [net (js d "return document.querySelector('.hosts .strip .port').getAttribute('aria-label').split(' ')[0]")]
    (click d {:css (str ".hosts .strip .port[aria-label='" net " network']")})
    (panel-is d (panel-id "net" net))
    (let [rows (js d (str "return [...document.querySelectorAll('.hosts .unit')].map(u => [u.classList.contains('off'), !!u.querySelector('.port[aria-label=\"" net " network\"]')])"))]
      (check (str "cards off " net " dim, cards on it stay") (every? (fn [[off on]] (not= off on)) rows))
      (check (str net " ports lit") (= (count (js d (str "return [...document.querySelectorAll('.port[aria-label=\"" net " network\"]')].filter(p => p.checkVisibility())")))
                                       (n-visible d ".port.on"))))
    (shot d "net-highlight")
    (let [member (first (texts d (str "section[aria-labelledby='" (panel-id "net" net) "'] tbody th button")))]
      (click d (in-panel d member))
      (check "network member opens its machine" (re-find #"^d-(host|guest)-" (first (panel d))))
      (check "highlight off after leaving the network" (zero? (js d "return document.querySelectorAll('#app.netfocus').length")))))
  (press d "Escape")
  (press d "n")
  (check "networks tab shows lanes" (pos? (n-visible d ".networks .lane")))
  (shot d "networks" :top)
  (let [lane (first (texts d ".networks .lane-btn .lane-name"))]
    (click d {:xpath (str "(//section[contains(@class,'lane')]//button[contains(@class,'lane-btn')][.//span[@class='lane-name' and text()='" lane "']])[1]")})
    (panel-is d (panel-id "net" lane))
    (check "lane marked selected" (= 1 (n-visible d ".lane.selected, .stub.selected"))))
  (when (pos? (n-visible d ".devices .more button"))
    (let [q {:css ".devices .more button"}
          lane-devices #(js d "const t = document.querySelector('.devices .more button').closest('.devices'); return [...t.querySelectorAll('.jack.device')].filter(x => x.checkVisibility()).length")
          total (parse-long (re-find #"\d+" (e/get-element-text d q)))]
      (check "long device list folds to 12" (= 12 (lane-devices)))
      (click d q)
      (check (str "show all reveals " total " devices") (= total (lane-devices)))
      (click d q)))
  (let [lane (js d "const ls = [...document.querySelectorAll('.networks section.lane:not(.stubs)')]; return (ls.find(l => l.querySelector('.devices .more')) ?? ls[0]).querySelector('.lane-name').textContent")
        cidr (js d (str "return [...document.querySelectorAll('.networks section.lane:not(.stubs)')].find(l => l.querySelector('.lane-name').textContent === '" lane "').querySelector('.cidr').textContent.split(' · ')[1]"))
        jacks (str "[...document.querySelectorAll('.networks section.lane:not(.stubs)')].find(l => l.querySelector('.lane-name').textContent === '" lane "').querySelectorAll('.jack')")]
    (search d cidr)
    (check (str "searching " cidr " shows every jack of " lane) (js d (str "return [..." jacks "].every(j => j.checkVisibility())")))
    (check "no show-all toggle while nothing is folded" (zero? (n-visible d ".networks .more")))
    (search d ""))
  (when-let [[device net] (js d "const sw = new Set([...document.querySelectorAll('.cabling .unit .label')].map(x => x.textContent)); const j = [...document.querySelectorAll('.lane .jack.device')].find(j => sw.has(j.querySelector('.name').textContent)); return j ? [j.querySelector('.name').textContent, j.closest('.lane').querySelector('.lane-name').textContent] : null")]
    (click d {:xpath (str "(//section[contains(@class,'lane')]//li[contains(@class,'device')]//button[.//span[@class='name' and text()='" device "']])[1]")})
    (panel-is d (panel-id "switch" device))
    (click d {:xpath (str "(//section[contains(@class,'lane')]//button[contains(@class,'lane-btn')][.//span[@class='lane-name' and text()='" net "']])[1]")})
    (click d {:xpath (str (open-panel d) "//table[caption='other devices']//button[normalize-space(.)='" device "']")})
    (check (str "the " net " panel links " device " to its switch panel") (= [(panel-id "switch" device)] (panel d))))
  (click d {:xpath "(//section[contains(@class,'lane')]//li[contains(@class,'jack') and not(contains(@class,'device'))]//button)[1]"})
  (check "lane jack opens a machine" (re-find #"^d-(host|guest)-" (first (panel d))))
  (press d "Escape")
  (press d "c")
  (let [switches (texts d ".cabling .unit .label")]
    (println "  switches" switches)
    (check "cabling tab shows switches" (pos? (count switches)))
    (shot d "cabling" :top)
    (let [sw (js d "return [...document.querySelectorAll('.cabling .unit')].find(u => u.querySelector('.uplink'))?.querySelector('.label').textContent ?? document.querySelector('.cabling .unit .label').textContent")]
      (click d {:xpath (str "//div[contains(@class,'cabling')]//button[contains(@class,'plate')][.//span[text()='" sw "']]")})
      (panel-is d (panel-id "switch" sw))
      (shot d "panel-switch")
      (when-let [up (first (texts d (str "section[aria-labelledby='" (panel-id "switch" sw) "'] .facts button")))]
        (click d (in-panel d up))
        (check "plugged-into port opens the upstream switch" (= [(panel-id "switch" (first (str/split up #"/")))] (panel d))))))
  (let [[machine] (js d "const s = [...document.querySelectorAll('.cabling .socket')].find(s => s.querySelector('.plug button')); return [s.querySelector('.plug button').textContent]")]
    (click d {:xpath (str "(//div[contains(@class,'cabling')]//li[contains(@class,'socket')][.//span[@class='plug']/button[text()='" machine "']]//button[contains(@class,'jack-btn')])[1]")})
    (check (str "port opens " machine) (some #{(first (panel d))} (map #(panel-id % machine) ["host" "guest" "switch"])))
    (check "the port is marked" (pos? (n-visible d ".cabling .socket.on"))))
  (let [net (js d "return document.querySelector('.cabling .socket .mode button').textContent")]
    (click d {:xpath (str "(//div[contains(@class,'cabling')]//span[@class='mode']/button[text()='" net "'])[1]")})
    (panel-is d (panel-id "net" net))
    (let [native (js d (str "return [...document.querySelectorAll('.cabling .socket')].filter(s => s.querySelector('.mode button').textContent === '" net "').length"))]
      (check (str "every port native to " net " lit") (= native (n-visible d ".cabling .socket.on"))))
    (shot d "cabling-net"))
  (press d "Escape")
  (press d "h")
  (let [guest (js d "return document.querySelector('.slot .name').textContent")
        host  (js d "return document.querySelector('.slot').closest('.unit').querySelector('.label').textContent")]
    (press d "/")
    (e/fill-human d {:css "input[type=search]"} guest {:mistake-prob 0})
    (e/wait 0.3)
    (check (str "search " guest " leaves its host " host) (some #{host} (texts d ".hosts .unit .label")))
    (check "search opens the host to the guest" (pos? (n-visible d ".hosts .slot.hit")))
    (press d "Escape")
    (press d "n")
    (check "search filters lanes" (every? #(str/includes? % guest) (texts d ".networks .cable:not(.devices) .jack")))
    (press d "c")
    (check "search filters switches" (< (n-visible d ".cabling .unit") (js d "return document.querySelectorAll('.cabling .unit').length")))
    (search d "")
    (check "clearing the search shows every switch again" (= (n-visible d ".cabling .unit") (js d "return document.querySelectorAll('.cabling .unit').length"))))
  (press d "Escape")
  (press d "h")
  (click d {:css ".hosts .unit .plate"})
  (check "a host opens" (= 1 (count (panel d))))
  (click d {:css ".panel .close"})
  (check "close button closes" (zero? (n-visible d ".panel"))))

(defn fits-width? [d] (js d "return document.documentElement.scrollWidth <= document.documentElement.clientWidth"))

(defn tap [d q]
  (e/js-execute d "arguments[0].scrollIntoView({block: 'center'})" (e/el->ref (e/query d q)))
  (e/click d q)
  (e/wait d 0.25))

(e/with-chrome-headless {:capabilities {:goog:chromeOptions {:mobileEmulation {:deviceMetrics {:width 390 :height 844 :pixelRatio 3 :touch true}}}}} d
  (e/go d url)
  (e/wait-predicate #(js d "return document.querySelector('.cabling')?.style.display === 'none'"))
  (e/wait 1)
  (doseq [[k tab] [["h" "hosts"] ["n" "networks"] ["c" "cabling"]]]
    (tap d {:css (str "#tab-" tab)})
    (check (str "phone: " tab " fits the screen width") (fits-width? d))
    (shot d (str "phone-" tab) :top))
  (tap d {:css "#tab-hosts"})
  (let [host (js d "return document.querySelector('.hosts .unit .label').textContent")]
    (tap d {:css ".hosts .unit .plate"})
    (panel-is d (panel-id "host" host))
    (check "phone: the panel covers the screen"
           (js d "const r = document.querySelector('.panel').getBoundingClientRect(), v = document.documentElement; return r.top === 0 && r.left === 0 && r.width === v.clientWidth && r.height === v.clientHeight"))
    (check "phone: the panel fits its width" (js d "const p = document.querySelector('.panel'); return p.scrollWidth <= p.clientWidth"))
    (check "phone: a long panel scrolls inside the screen"
           (js d "const p = document.querySelector('.panel'); p.scrollTop = p.scrollHeight; const last = [...p.querySelectorAll('.detail')].find(x => x.checkVisibility()).lastElementChild.getBoundingClientRect(); p.scrollTop = 0; return last.bottom <= window.innerHeight"))
    (shot d "phone-panel-host")
    (when-let [svc (first (texts d (str "section[aria-labelledby='" (panel-id "host" host) "'] .svcs button")))]
      (tap d (in-panel d svc))
      (panel-is d (panel-id "service" svc)))
    (js d "const p = document.querySelector('.panel'); p.scrollTop = p.scrollHeight")
    (e/wait d 0.2)
    (check "phone: close stays on screen while the panel scrolls"
           (js d "const r = document.querySelector('.panel .close').getBoundingClientRect(); return r.top >= 0 && r.bottom <= window.innerHeight"))
    (tap d {:css ".panel .close"})
    (check "phone: close button closes" (zero? (n-visible d ".panel")))))

(println (if (zero? @failures) "all checks passed" (str @failures " checks failed")))
(System/exit (if (zero? @failures) 0 1))
