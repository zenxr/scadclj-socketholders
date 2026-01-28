(ns zenxr.openscad-playground
  (:require
    [clojure.java.io :as io]
    [scad-clj.model :as m]
    [scad-clj.scad  :as s]))


;; === PARAMS START ===
;; Socket size to actual diameters, include ~1mm for tolerances
(def sockets
  [{:name "13s" :diameter 18.9}
   {:name "5t", :diameter 12.9}
   {:name "12s" :diameter 17.93}
   {:name "5.5t", :diameter 13}
   {:name "11s" :diameter 16.95}
   {:name "6t", :diameter 13}
   {:name "10s" :diameter 15}
   {:name "7t", :diameter 13}
   {:name "9s" :diameter 13.95}
   {:name "8t", :diameter 13}
   {:name "8s" :diameter 13}
   {:name "9t", :diameter 14.2}
   {:name "7s" :diameter 13}
   {:name "10t", :diameter 14.95}
   {:name "6s" :diameter 13}
   {:name "11t", :diameter 17}
   {:name "5.5s" :diameter 13}
   {:name "12t", :diameter 17.9}
   {:name "5s" :diameter 13}])


;; parameters for socket and tray dimenions
(def socket-padding 2)
(def tray-height 14.6)
(def resolution 60)


;; parameters for the ratchet-end square drive nub
(def holder-cube-width 6)
(def holder-cube-length 6)
(def holder-cube-height 9)
(def holder-cyl-height 0)
(def holder-cyl-diameter 0)


;; set false to align large-to-small in a single line
;; true for staggered like: 17 16 15 14
;;                           10 11 12 13
(def holder-staggered? true)


;; Don't reorder sockets. Particularly handy for custom layouts. Note that even when staggered in this mode sockets
;; should be ordered left to right (no consideration for "rows")
(def sort? false)


;; === PARAMS END ===


(def socket-height 50) ; should never need to tamper with this one

(defn sort-zigzag-by
  [k coll]
  (let [s (sort-by k coll)]
    (take (count coll)
          (mapcat vector
                  (reverse s)
                  s))))


(defn place-sockets
  [sockets]
  (second
    (reduce
      (fn [[x acc] {:keys [diameter] :as s}]
        (let [next-x (+ x diameter socket-padding)]
          [next-x
           (conj acc (assoc s :placement [(+ x (/ diameter 2)) 0 (/ socket-height 2)]))]))
      [0 []]
      sockets)))


(defn place-staggered
  [sockets]
  (second
    (reduce
      (fn [[[prevx currentx i] acc] {:keys [placement] :as s}]
        (let [x (nth placement 0)
              z (nth placement 2)
              sign (if (even? i) 1.0 -1.0)
              shifted-x (+ currentx (/ (- x prevx) 1.7))
              shifted-y (+ (if (zero? prevx) (* 2 socket-padding) 0) (* sign (/ (- x prevx)  2.3)))]
          [[x shifted-x (inc i)]
           (conj acc (assoc s :placement [shifted-x shifted-y z]))]))
      [[0 0 0] []]
      sockets)))


(def assoc-placement
  (let [skts (cond->> sockets
               sort? (sort-by :diameter)
               sort? reverse
               (and sort? holder-staggered?) (sort-zigzag-by :diameter)
               true place-sockets
               holder-staggered? place-staggered)]
    skts))


(defn assoc-cavity
  []
  (map (fn [m]
         (->>
           (m/cylinder (/ (:diameter m) 2) socket-height)
           (m/with-fn resolution)
           (assoc m :cavity)))
       assoc-placement))


(defn socket-holder
  []
  (m/union (->> (m/cube holder-cube-width holder-cube-length holder-cube-height)
                (m/translate [0 0 (/ holder-cube-height 2)]))
           (->> (if (zero? holder-cyl-diameter)
                  nil
                  (->> (m/cylinder (/ holder-cyl-diameter 2) holder-cyl-height)
                       (m/translate [0 0 (+ holder-cube-height (/ holder-cyl-height 2))])
                       (m/with-fn resolution))))))


(defn socket-filet
  [diameter]
  (->>
    (m/difference (->> (m/square socket-padding socket-padding)
                       (m/translate [(/ socket-padding 2) (/ socket-padding 2) 0]))
                  (->> (m/circle socket-padding)
                       (m/translate [socket-padding, socket-padding, 0])))
    (m/rotate (m/deg->rad 180) [0 1 0])
    (m/rotate (m/deg->rad 180) [0 0 1])
    (m/translate [(/ diameter 2) (/ socket-padding 2) 0])
    (m/extrude-rotate)
    (m/with-fn resolution)))


(def model
  (let [skts (assoc-cavity)]
    (binding [m/*fn* resolution]
      (m/union
        (m/difference
          ;; 1: the box itself
          ;; todo: this could be a lot cleaner and currently
          ;; todo: ... has an extra minkowski after chopping tray height
          (m/difference
            (m/minkowski
              (m/intersection
                (m/translate [0 0 (/ (- tray-height 2) 2)] (m/cube 800 800 (- tray-height 2)))
                (m/translate [0 0 -5]
                             (m/minkowski
                               (m/minkowski
                                 (m/hull
                                   (map (fn [m] (m/translate (:placement m) (:cavity m))) skts)) (m/cube 2 2 2))
                               (m/sphere 2))))
              (m/sphere 2))
            (m/translate [0 0 -50] (m/cube 600 600 100)))
          ;; 2: with the socket holders removed
          (map (fn [m]
                 (->>
                   (:cavity m)
                   (m/translate (mapv + (:placement m) [0 0 (+ 1.8 (/ socket-padding 2))])))) skts)
          ;; 3: and filets cut around holder top holes
          (map (fn [m]
                 (->>
                   (socket-filet (:diameter m))
                   (m/translate
                     (let [[x y] (:placement m)]
                       [x y (- tray-height (/ socket-padding 2) -0.1)])))) skts))
        ;; 4: and socket holders added into the cavities
        (map (fn [m]
               (->>
                 (socket-holder)
                 (m/translate (:placement m))
                 (m/translate
                   [0 0 (+ (/ socket-height -2) 1.8 -0.1)])))
             skts)))))


(defn write-scad!
  [& _]
  (let [out (io/file "out.scad")]
    (spit out (s/write-scad model))
    (println "Wrote" (.getPath out))))


(write-scad!)
