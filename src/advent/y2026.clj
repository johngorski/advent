(ns advent.y2026
  (:require
   [advent.grid :as grids :refer [v+ v-]]
   ;; [advent.puzzle :as puzzle]
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.set :as sets]
   [clojure.string :as string]
   [clojure.zip :as zip]
   [instaparse.core :as insta]
   ))

(defn in-string [day]
  (slurp (io/resource (str "2026/" day ".txt"))))

(defn in-lines [day]
  (string/split-lines (slurp (io/resource (str "2026/" day ".txt")))))

(defn in [day]
  (map edn/read-string
       (string/split-lines (slurp (io/resource (str "2026/" day ".txt"))))))

;; Day 2

(def colors (seq "roygbv"))

(def color-indices
  (zipmap colors (range 6)))

(defn color-idx [c]
  (get color-indices c))

(color-idx \b)
;; => 4

(defn color-dist [a b]
  (loop [acc 0
         a-idx (color-idx a)
         b-idx (color-idx b)]
    (let [dist (+ acc (- b-idx a-idx))]
      (if (< 0 dist)
        dist
        (recur (- 6 a-idx) 0 b-idx)
        ))))

(color-dist \b \b) ;; should be 6
(color-dist \y \b) ;; should be 2
(color-dist \o \o) ;; should be 6

(map (fn [a]
       (map (fn [b]
              (color-dist a b))
            colors))
     colors)
'((6 1 2 3 4 5)
  (5 6 1 2 3 4)
  (4 5 6 1 2 3)
  (3 4 5 6 1 2)
  (2 3 4 5 6 1)
  (1 2 3 4 5 6))

(defn prog-dist [prog-seq]
  (loop [acc 0
         at \r
         [to & remaining] prog-seq]
    (if to
      (recur (+ acc (color-dist at to)) to remaining)
      acc)))

(prog-dist "roygbv") ;; should be 11
;; => 11
(prog-dist "vbgyor") ;; should be 30
;; => 30
(prog-dist "vvvvvv") ;; should be 35
;; => 35

(prog-dist (string/trim (in-string 2)))
;; => 3756 ;; part 1

(frequencies "abc")

;; Is best going to be
;; - exhaust r
;; - then v, b, y, o?

;; Rearranged dist would also be (+ (* 6 (dec num-matches) #_fenceposts!) (transition-dist))
;; over each transition.
;; Which will always be 5.
;; So 5 are the fences, when there is a fencepost. My input is missing a y post, so
;; a double-fencepost is a risk. Tricky-tricky. Also makes that distance the dist from
;; \b to \o. One extra further.

(def day-2-freqs
  (frequencies (string/trim (in-string 2))))
;; => {\g 257, \v 117, \o 199, \b 264, \r 205}

()



