;; A compile that starts while another form is being emitted gets emit state of
;; its own (#2193). Each case binds the emitter's collectors the way an outer
;; emit has them bound, starts a compile inside, and checks that the compile
;; works and that nothing of it landed in the outer collectors.
(ns nested-compile
  (:require [jolt.backend-scheme.hoist :as h]
            [jolt.backend-scheme.session :as s]))

(def failures (atom []))

(defn- fail! [case msg] (swap! failures conj [case msg]))

(defn- under-outer-emit
  "Run THUNK with the collectors an outer emit binds; answer what they hold
  afterwards, beside THUNK's value or what it threw."
  [thunk]
  (let [pool (atom {}) ids (atom {}) cells (atom []) ltp (atom []) cs (atom {})
        r (binding [h/*const-pool* pool h/*const-ids* ids h/*cache-cells* cells
                    h/*load-time-pool* ltp s/*callsites* cs s/*unit-line-base* 5000
                    s/*in-fn?* true s/*in-emit?* true]
            (try {:value (thunk)} (catch Throwable t {:threw (ex-message t)})))]
    (assoc r :leaked (cond-> {}
                       (seq @pool) (assoc :const-pool (vec (keys @pool)))
                       (seq @ids) (assoc :const-ids (count @ids))
                       (seq @cells) (assoc :cache-cells @cells)
                       (seq @ltp) (assoc :load-time-pool @ltp)
                       (seq @cs) (assoc :callsites @cs)))))

(defn- check [case expected thunk]
  (let [{:keys [value threw leaked]} (under-outer-emit thunk)]
    (cond
      threw (fail! case (str "threw: " threw))
      (not= expected value) (fail! case (str "answered " (pr-str value)))
      (seq leaked) (fail! case (str "leaked into the outer emit: " (pr-str leaked))))))

;; direct-linked eval goes through the compiled back end, not Tier-0
(check :direct-link-eval [7 "{:zzleak 7}"]
       (fn []
         (binding [*compiler-options* {:direct-linking true}]
           (eval '(defn nested-dl [m] [(:zzleak m) (str m)])))
         ((resolve 'nested-compile/nested-dl) {:zzleak 7})))

(check :direct-link-expr [3 :kk]
       (fn []
         (binding [*compiler-options* {:direct-linking true}]
           (eval '(let [m {:a 3}] [(get m :a) :kk])))))

;; a fn Tier-0 runs, made hot inside the outer emit, tiers up there
(def hot (eval '(fn [m] [(:zzhot m) [:k (count m)] (str (:zzhot m))])))
(check :tier-up [1 [:k 1] "1"]
       (fn [] (peek (mapv (fn [_] (hot {:zzhot 1})) (range 3000)))))

(if (empty? @failures)
  (println "NESTED-COMPILE OK")
  (do (doseq [[c m] @failures] (println "NESTED-COMPILE FAIL" c m))
      (System/exit 1)))
