(use [clojure.string])

;; plan:
;; get *set* of tree positions
;; then foreach position
;; get the number of squares for which that position is the nw corner
;; (we do as a set so 

(defn where [needle string]
  (filter #(= needle (.charAt string %))
          (range (.length string))))

(def lines (mapv vec ["#...#"
                      "....."
                      "..#.#"
                      "....."
                      "#.#.#"]))
