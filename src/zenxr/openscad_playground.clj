(ns zenxr.openscad-playground
  (:require
    [clojure.java.io :as io]
    [scad-clj.model :as m]
    [scad-clj.scad  :as s]))


(def sockets
  [{:name 17 :diameter 24.9}
   {:name 16 :diameter 23}
   {:name 15 :diameter 22.9}
   {:name 14 :diameter 20.85}
   {:name 13 :diameter 18.85}
   {:name 12 :diameter 17.82}
   {:name 11 :diameter 17.82}
   {:name 10 :diameter 17.82}])


(defn sort-zigzag-by
  [k coll]
  (let [s (sort-by k coll)]
    (take (count coll)
          (mapcat vector
                  (reverse s)
                  s))))


(def socket-height 50)
(def socket-padding 3)
(def tray-height 30)


;; 3/8 socket holder dimenions
(def holder-cube-width 8.75)
(def holder-cube-length 8.75)
(def holder-cube-height 12)
(def holder-cyl-height 23)
(def holder-cyl-diameter 4.85)
(def holder-staggered? true)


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
               true (sort-by :diameter)
               true reverse
               holder-staggered? (sort-zigzag-by :diameter)
               true place-sockets
               holder-staggered? place-staggered)]
    skts))


(defn assoc-cavity
  []
  (map (fn [m] (assoc m :cavity (m/cylinder (/ (:diameter m) 2) socket-height))) assoc-placement))


(defn socket-holder
  []
  (m/union (->> (m/cube holder-cube-width holder-cube-length holder-cube-height)
                (m/translate [0 0 (/ holder-cube-height 2)]))
           (->> (m/cylinder (/ holder-cyl-diameter 2) holder-cyl-height)
                (m/translate [0 0 (+ holder-cube-height (/ holder-cyl-height))]))))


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
    (m/extrude-rotate)))


(def model
  (let [skts (assoc-cavity)]
    (binding [m/*fn* 60]
      (m/union
        (m/difference
          ;; 1: the box itself
          (m/difference
            (m/minkowski
              (m/intersection
                (m/translate [0 0 (/ (- tray-height 2) 2)] (m/cube 400 400 (- tray-height 2)))
                (m/translate [0 0 -5]
                             (m/minkowski
                               (m/minkowski
                                 (m/hull
                                   (map (fn [m] (m/translate (:placement m) (:cavity m))) skts)) (m/cube 2 2 2))
                               (m/sphere 2))))
              (m/sphere 2))
            (m/translate [0 0 -50] (m/cube 400 400 100)))
          ;; 2: with the socket holders removed
          (map (fn [m] (m/translate [0 0 (+ 2.8 (/ socket-padding 2))] (m/translate (:placement m) (:cavity m)))) skts)
          ;; 3: and filets cut around holders
          (map (fn [m] (m/translate [0 0 (+ 2.8 (/ socket-padding 4))] (m/translate (:placement m) (socket-filet (:diameter m))))) skts))
        (map (fn [m]
               (m/translate
                 [0 0 (+ (/ socket-height -2) 3)]
                 (m/translate (:placement m) (socket-holder))))
             skts)))))


(defn write-scad!
  [& _]
  (let [out (io/file "out.scad")]
    (spit out (s/write-scad model))
    (println "Wrote" (.getPath out))))


(write-scad!)
