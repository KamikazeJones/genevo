(ns genevo
  (:require [clojure.string :as str]))

(def MAXPOP 500)

(defn rand-int-cs [n]
  (int (* (rand) n)))

(defn roundy [x]
  (if (>= x 0)
    (int (js/Math.floor (+ x 0.5001)))
    (int (js/Math.ceil (- x 0.5001)))))

(defn fitness [multab]
  (reduce
    (fn [acc y]
      (reduce
        (fn [acc2 x]
          (let [idx (+ (* y 10) x)
                v (- (nth multab idx) (* (inc x) (inc y)))]
            (+ acc2 (* v v))))
        acc
        (range 10)))
    0
    (range 10)))

(defn new-individuum []
  (let [multab (vec (repeatedly 100 #( / (rand-int-cs 1001) 10.0)))]
    {:multab multab
     :fit (fitness multab)}))

(defn crossover-individual [child partner]
  (let [pm (:multab partner)]
    (loop [y 0
           mb (:multab child)]
      (if (< y 10)
        (let [c (rand-int-cs 2)
              t (rand-int-cs 2)
              mb2 (if (< c 1)
                    (if (< t 1)
                      ;; Zeilenweise kopieren
                      (loop [i 0 m mb]
                        (if (< i 10)
                          (recur (inc i) (assoc m (+ (* y 10) i) (nth pm (+ (* y 10) i))))
                          m))
                      ;; Spaltenweise kopieren
                      (loop [i 0 m mb]
                        (if (< i 10)
                          (recur (inc i) (assoc m (+ (* i 10) y) (nth pm (+ (* i 10) y))))
                          m)))
                    mb)]
          (recur (inc y) mb2))
        (assoc child :multab mb :fit (fitness mb))))))

(defn individuum-str [indiv]
  (let [mb (:multab indiv)]
    (apply str
           (for [y (range 10)]
             (str
              (apply str
                     (for [x (range 10)]
                       (let [idx (+ (* y 10) x)
                             v (nth mb idx)
                             r (roundy v)
                             d (js/Math.abs (- r (* (inc x) (inc y))))]
                         (str " |" (.toFixed v 1) "/" r "/" d))))
              "\n")))))

(defn mutate-individual [indiv scale frequency]
  (let [nmut (roundy (+ frequency 0.5))
        maxdelta (max 1 (roundy (* scale 10)))]
    (loop [i 0
           mb (:multab indiv)]
      (if (< i nmut)
        (let [idx (rand-int-cs 100)
              sign (if (< (rand-int-cs 2) 1) -1 1)
              delta (/ (rand-int-cs (inc maxdelta)) 10.0)
              old (nth mb idx)
              newv (+ old (* sign delta))
              mb2 (assoc mb idx newv)]
          (recur (inc i) mb2))
        {:multab mb :fit (fitness mb)}))))

(defn select-parent [popset]
  (let [t (rand-int-cs (* MAXPOP MAXPOP))
        k (int (js/Math.pow t (/ 1 3)))]
    (nth popset k)))

(defn new-population [scale frequency mutafunc]
  {:popset (vec (concat (vec (repeatedly MAXPOP new-individuum))
                        (vec (repeat MAXPOP nil))))
   :scaleStart scale
   :frequencyStart frequency
   :scale scale
   :frequency frequency
   :mutafunc mutafunc})

(defn crossing [pop]
  (let [ps (:popset pop)
        first-half (subvec ps 0 MAXPOP)
        children (loop [i 0 acc []]
                   (if (< i MAXPOP)
                     (let [parent (select-parent first-half)
                           partner (select-parent first-half)
                           child (assoc (new-individuum) :multab (vec (:multab parent)))
                           child2 (crossover-individual child partner)]
                       (recur (inc i) (conj acc child2)))
                     acc))]
    (assoc pop :popset (vec (concat first-half children)))))

(defn mutating [pop]
  (let [ps (:popset pop)
        second (subvec ps MAXPOP (* 2 MAXPOP))
        mutated (mapv #(mutate-individual % (:scale pop) (:frequency pop)) second)
        new-popset (vec (concat (subvec ps 0 MAXPOP) mutated))]
    (assoc pop :popset new-popset)))

(defn selection [pop]
  (assoc pop :popset (vec (sort-by :fit (:popset pop)))))

(defn mutparam [sc fr n c]
  (let [factor (/ (- c n) c)]
    [(* sc factor) (* fr factor)]))

(defn evolve [pop count]
  (loop [i 0 p pop]
    (if (< i count)
      (let [p1 (crossing p)
            p2 (mutating p1)
            p3 (selection p2)
            [ns nf] ((:mutafunc p3) (:scaleStart p3) (:frequencyStart p3) i count)
            p4 (assoc p3 :scale ns :frequency nf)]
        (println "===============")
        (println (str (:scale p4) "," (:frequency p4)))
        (let [ps (:popset p4)]
          (println (:fit (nth ps 0)) (:fit (nth ps (quot MAXPOP 2))) (:fit (nth ps (dec MAXPOP)))))
        (recur (inc i) p4))
      p)))

;; Example entry
(defn -main []
  (println "Run 1:")
  (let [p (new-population 10 4 mutparam)
        res (evolve p 500)
        best (nth (:popset res) 0)]
    (println "Best fitness:" (:fit best))
    (println "Example row:" (take 10 (:multab best)))))

(set! *main-cli-fn* -main)