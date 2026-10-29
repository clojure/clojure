;   Copyright (c) Rich Hickey. All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file epl-v10.html at the root of this distribution.
;   By using this software in any fashion, you are agreeing to be bound by
;   the terms of this license.
;   You must not remove this notice, or any other, from this software.

; Author: Frantisek Sodomka


(ns clojure.test-clojure.data-structures
  (:use clojure.test
        [clojure.test.generative :exclude (is)])
  (:require [clojure.test-clojure.generators :as cgen]
            [clojure.data.generators :as gen]
            [clojure.string :as string])
  (:import [java.util Collection]))


;; *** Helper functions ***

(defn diff [s1 s2]
  (seq (reduce disj (set s1) (set s2))))


;; *** Generative ***
(defspec subcollection-counts-are-consistent
  identity
  [^{:tag cgen/ednable-collection} coll]
  (let [n (count coll)]
    (dotimes [i n]
      (is (= n
             (+ i (count (nthnext coll i)))
             (+ i (count (drop i coll))))))))

(defn- transient? [x]
  (instance? clojure.lang.ITransientCollection x))

(defn gen-transient-set-action []
  (gen/rand-nth [[#(conj! %1 %2) #(conj %1 %2) (gen/uniform -100 100)]
                 [#(disj! %1 %2) #(disj %1 %2) (gen/uniform -100 100)]
                 [#(deref (future (conj! %1 %2))) #(conj %1 %2) (gen/uniform -100 100)]
                 [#(deref (future (disj! %1 %2))) #(disj %1 %2) (gen/uniform -100 100)]
                 [persistent! identity]
                 [identity transient]]))

(defn gen-transient-set-actions []
  (gen/reps #(gen/uniform 0 100) gen-transient-set-action))

(defn tempty? [t]
  (= (count t) 0))

(defn gen-transient-vector-action []
  (gen/rand-nth [[#(conj! %1 %2) #(conj %1 %2) (gen/uniform -100 100)]
                 [(fn [v _] (if (tempty? v) v (pop! v)))
                  (fn [v _] (if (tempty? v) v (pop v)))
                  (gen/uniform -100 100)]
                 [#(deref (future (conj! %1 %2))) #(conj %1 %2) (gen/uniform -100 100)]
                 [(fn [v _] (if (tempty? v) v (deref (future (pop! v)))))
                  (fn [v _] (if (tempty? v) v (pop v)))
                  (gen/uniform -100 100)]
                 [persistent! identity]
                 [identity transient]]))

(defn gen-transient-vector-actions []
  (gen/reps #(gen/uniform 0 100) gen-transient-vector-action))

(defn gen-transient-map-action []
  (gen/rand-nth [[#(assoc! %1 %2 %2) #(assoc %1 %2 %2) (gen/uniform -100 100)]
                 [#(dissoc! %1 %2) #(dissoc %1 %2) (gen/uniform -100 100)]
                 [#(deref (future (assoc! %1 %2 %2))) #(assoc %1 %2 %2) (gen/uniform -100 100)]
                 [#(deref (future (dissoc! %1 %2))) #(dissoc %1 %2) (gen/uniform -100 100)]
                 [persistent! identity]
                 [identity transient]]))

(defn gen-transient-map-actions []
  (gen/reps #(gen/uniform 0 100) gen-transient-map-action))

(defn assert-same-collection [a b]
  (assert (= (count a) (count b) (.size a) (.size b)))
  (assert (= a b))
  (assert (= b a))
  (assert (.equals ^Object a b))
  (assert (.equals ^Object b a))
  (assert (= (hash a) (hash b)))
  (assert (= (.hashCode ^Object a) (.hashCode ^Object b)))
  (assert (= a
             (into (empty a) a)
             (into (empty b) b)
             (into (empty a) b)
             (into (empty b) a))))

(defn apply-actions [coll actions]
  (reduce (fn [c [tfunc pfunc & args]]
            (apply (if (transient? c) tfunc pfunc) c args))
          coll
          actions))

(defn to-persistent [c]
  (if (transient? c) (persistent! c) c))

(defspec same-output-persistent-transient-set
  identity
  [^{:tag clojure.test-clojure.data-structures/gen-transient-set-actions} actions]
  (assert-same-collection
   (to-persistent (apply-actions #{} actions))
   (to-persistent (apply-actions #{} actions))))

(defspec same-output-persistent-transient-vector
  identity
  [^{:tag clojure.test-clojure.data-structures/gen-transient-vector-actions} actions]
  (assert-same-collection
   (to-persistent (apply-actions [] actions))
   (to-persistent (apply-actions [] actions))))

(defspec same-output-persistent-transient-map
  identity
  [^{:tag clojure.test-clojure.data-structures/gen-transient-map-actions} actions]
  (assert-same-collection
   (to-persistent (apply-actions clojure.lang.PersistentArrayMap/EMPTY actions))
   (to-persistent (apply-actions clojure.lang.PersistentArrayMap/EMPTY actions)))
  (assert-same-collection
   (to-persistent (apply-actions clojure.lang.PersistentHashMap/EMPTY actions))
   (to-persistent (apply-actions clojure.lang.PersistentHashMap/EMPTY actions))))

;; *** General ***

(defstruct equality-struct :a :b)

(deftest test-equality
  ; nil is not equal to any other value
  (are [x] (not (= nil x))
      true false
      0 0.0
      \space
      "" #""
      () [] #{} {}
      (lazy-seq nil)  ; SVN 1292: fixed (= (lazy-seq nil) nil)
      (lazy-seq ())
      (lazy-seq [])
      (lazy-seq {})
      (lazy-seq #{})
      (lazy-seq "")
      (lazy-seq (into-array []))
      (new Object) )

  ; numbers equality across types (see tests below - NOT IMPLEMENTED YET)

  ; ratios
  (is (== 1/2 0.5))
  (is (== 1/1000 0.001))
  (is (not= 2/3 0.6666666666666666))

  ; vectors equal other seqs by items equality
  (are [x y] (= x y)
      '() []        ; regression fixed in r1208; was not equal
      '(1) [1]
      '(1 2) [1 2]

      [] '()        ; same again, but vectors first
      [1] '(1)
      [1 2] '(1 2) )
  (is (not= [1 2] '(2 1)))  ; order of items matters

  ; list and vector vs. set and map
  (are [x y] (not= x y)
      ; only () equals []
      () #{}
      () {}
      [] #{}
      [] {}
      #{} {}
      ; only '(1) equals [1]
      '(1) #{1}
      [1] #{1} )

  ; sorted-map, hash-map and array-map - classes differ, but content is equal
  
;; TODO: reimplement all-are with new do-template?  
;;   (all-are (not= (class _1) (class _2))
;;       (sorted-map :a 1)
;;       (hash-map   :a 1)
;;       (array-map  :a 1))
;;   (all-are (= _1 _2)
;;       (sorted-map)
;;       (hash-map)
;;       (array-map))
;;   (all-are (= _1 _2)
;;       (sorted-map :a 1)
;;       (hash-map   :a 1)
;;       (array-map  :a 1))
;;   (all-are (= _1 _2)
;;       (sorted-map :a 1 :z 3 :c 2)
;;       (hash-map   :a 1 :z 3 :c 2)
;;       (array-map  :a 1 :z 3 :c 2))

  ; struct-map vs. sorted-map, hash-map and array-map
  (are [x] (and (not= (class (struct equality-struct 1 2)) (class x))
                (= (struct equality-struct 1 2) x))
      (sorted-map-by compare :a 1 :b 2)
      (sorted-map :a 1 :b 2)
      (hash-map   :a 1 :b 2)
      (array-map  :a 1 :b 2))

  (is (not= (sorted-set :a) (sorted-set 1)))

  ; sorted-set vs. hash-set
  (is (not= (class (sorted-set 1)) (class (hash-set 1))))
  (are [x y] (= x y)
      (sorted-set-by <) (hash-set)
      (sorted-set-by < 1) (hash-set 1)
      (sorted-set-by < 3 2 1) (hash-set 3 2 1)
      (sorted-set) (hash-set)
      (sorted-set 1) (hash-set 1)
      (sorted-set 3 2 1) (hash-set 3 2 1) ))


;; *** Collections ***

(deftest test-count
  (let [EMPTY clojure.lang.PersistentQueue/EMPTY]
    (are [x y] (= (count x) y)
         EMPTY 0 
         (into EMPTY [:a :b]) 2
         (-> (into EMPTY [:a :b]) pop pop) 0
         
         nil 0

         () 0
         '(1) 1
         '(1 2 3) 3

         [] 0
         [1] 1
         [1 2 3] 3

         #{} 0
         #{1} 1
         #{1 2 3} 3

         {} 0
         {:a 1} 1
         {:a 1 :b 2 :c 3} 3

         "" 0
         "a" 1
         "abc" 3

         (into-array []) 0
         (into-array [1]) 1
         (into-array [1 2 3]) 3

         (java.util.ArrayList. []) 0
         (java.util.ArrayList. [1]) 1
         (java.util.ArrayList. [1 2 3]) 3

         (java.util.HashMap. {}) 0
         (java.util.HashMap. {:a 1}) 1
         (java.util.HashMap. {:a 1 :b 2 :c 3}) 3 ))

  ; different types
  (are [x]  (= (count [x]) 1)
      nil true false
      0 0.0 "" \space
      () [] #{} {}  ))


(deftest test-conj
  ; doesn't work on strings or arrays
  (is (thrown? ClassCastException (conj "" \a)))
  (is (thrown? ClassCastException (conj (into-array []) 1)))

  (are [x y] (= x y)
      (conj nil 1) '(1)
      (conj nil 3 2 1) '(1 2 3)

      (conj nil nil) '(nil)
      (conj nil nil nil) '(nil nil)
      (conj nil nil nil 1) '(1 nil nil)

      ; list -> conj puts the item at the front of the list
      (conj () 1) '(1)
      (conj () 1 2) '(2 1)

      (conj '(2 3) 1) '(1 2 3)
      (conj '(2 3) 1 4 3) '(3 4 1 2 3)

      (conj () nil) '(nil)
      (conj () ()) '(())

      ; vector -> conj puts the item at the end of the vector
      (conj [] 1) [1]
      (conj [] 1 2) [1 2]

      (conj [2 3] 1) [2 3 1]
      (conj [2 3] 1 4 3) [2 3 1 4 3]

      (conj [] nil) [nil]
      (conj [] []) [[]]

      ; map -> conj expects another (possibly single entry) map as the item,
      ;   and returns a new map which is the old map plus the entries
      ;   from the new, which may overwrite entries of the old.
      ;   conj also accepts a MapEntry or a vector of two items (key and value).
      (conj {} {}) {}
      (conj {} {:a 1}) {:a 1}
      (conj {} {:a 1 :b 2}) {:a 1 :b 2}
      (conj {} {:a 1 :b 2} {:c 3}) {:a 1 :b 2 :c 3}
      (conj {} {:a 1 :b 2} {:a 3 :c 4}) {:a 3 :b 2 :c 4}

      (conj {:a 1} {:a 7}) {:a 7}
      (conj {:a 1} {:b 2}) {:a 1 :b 2}
      (conj {:a 1} {:a 7 :b 2}) {:a 7 :b 2}
      (conj {:a 1} {:a 7 :b 2} {:c 3}) {:a 7 :b 2 :c 3}
      (conj {:a 1} {:a 7 :b 2} {:b 4 :c 5}) {:a 7 :b 4 :c 5}

      (conj {} (first {:a 1})) {:a 1}           ; MapEntry
      (conj {:a 1} (first {:b 2})) {:a 1 :b 2}
      (conj {:a 1} (first {:a 7})) {:a 7}
      (conj {:a 1} (first {:b 2}) (first {:a 5})) {:a 5 :b 2}

      (conj {} [:a 1]) {:a 1}                   ; vector
      (conj {:a 1} [:b 2]) {:a 1 :b 2}
      (conj {:a 1} [:a 7]) {:a 7}
      (conj {:a 1} [:b 2] [:a 5]) {:a 5 :b 2}

      (conj {} {nil {}}) {nil {}}
      (conj {} {{} nil}) {{} nil}
      (conj {} {{} {}}) {{} {}}

      ; set
      (conj #{} 1) #{1}
      (conj #{} 1 2 3) #{1 2 3}

      (conj #{2 3} 1) #{3 1 2}
      (conj #{3 2} 1) #{1 2 3}

      (conj #{2 3} 2) #{2 3}
      (conj #{2 3} 2 3) #{2 3}
      (conj #{2 3} 4 1 2 3) #{1 2 3 4}

      (conj #{} nil) #{nil}
      (conj #{} #{}) #{#{}} ))


;; *** Lists and Vectors ***

(deftest test-peek
  ; doesn't work for sets and maps
  (is (thrown? ClassCastException (peek #{1})))
  (is (thrown? ClassCastException (peek {:a 1})))

  (are [x y] (= x y)
      (peek nil) nil

      ; list = first
      (peek ()) nil
      (peek '(1)) 1
      (peek '(1 2 3)) 1

      (peek '(nil)) nil     ; special cases
      (peek '(1 nil)) 1
      (peek '(nil 2)) nil
      (peek '(())) ()
      (peek '(() nil)) ()
      (peek '(() 2 nil)) ()

      ; vector = last
      (peek []) nil
      (peek [1]) 1
      (peek [1 2 3]) 3

      (peek [nil]) nil      ; special cases
      (peek [1 nil]) nil
      (peek [nil 2]) 2
      (peek [[]]) []
      (peek [[] nil]) nil
      (peek [[] 2 nil]) nil ))


(deftest test-pop
  ; doesn't work for sets and maps
  (is (thrown? ClassCastException (pop #{1})))
  (is (thrown? ClassCastException (pop #{:a 1})))

  ; collection cannot be empty
  (is (thrown? IllegalStateException (pop ())))
  (is (thrown? IllegalStateException (pop [])))

  (are [x y] (= x y)
      (pop nil) nil

      ; list - pop first
      (pop '(1)) ()
      (pop '(1 2 3)) '(2 3)

      (pop '(nil)) ()
      (pop '(1 nil)) '(nil)
      (pop '(nil 2)) '(2)
      (pop '(())) ()
      (pop '(() nil)) '(nil)
      (pop '(() 2 nil)) '(2 nil)

      ; vector - pop last
      (pop [1]) []
      (pop [1 2 3]) [1 2]

      (pop [nil]) []
      (pop [1 nil]) [1]
      (pop [nil 2]) [nil]
      (pop [[]]) []
      (pop [[] nil]) [[]]
      (pop [[] 2 nil]) [[] 2] ))


;; *** Lists (IPersistentList) ***

(deftest test-list
  (are [x]  (list? x)
      ()
      '()
      (list)
      (list 1 2 3) )

  ; order is important
  (are [x y] (not (= x y))
      (list 1 2) (list 2 1)
      (list 3 1 2) (list 1 2 3) )

  (are [x y] (= x y)
      '() ()
      (list) '()
      (list 1) '(1)
      (list 1 2) '(1 2)

      ; nesting
      (list 1 (list 2 3) (list 3 (list 4 5 (list 6 (list 7)))))
        '(1 (2 3) (3 (4 5 (6 (7)))))

      ; different data structures
      (list true false nil)
        '(true false nil)
      (list 1 2.5 2/3 "ab" \x 'cd :kw)
        '(1 2.5 2/3 "ab" \x cd :kw)
      (list (list 1 2) [3 4] {:a 1 :b 2} #{:c :d})
        '((1 2) [3 4] {:a 1 :b 2} #{:c :d})

      ; evaluation
      (list (+ 1 2) [(+ 2 3) 'a] (list (* 2 3) 8))
        '(3 [5 a] (6 8))

      ; special cases
      (list nil) '(nil)
      (list 1 nil) '(1 nil)
      (list nil 2) '(nil 2)
      (list ()) '(())
      (list 1 ()) '(1 ())
      (list () 2) '(() 2) ))


;; *** Maps (IPersistentMap) ***

(deftest test-find
  (are [x y] (= x y)
      (find {} :a) nil

      (find {:a 1} :a) [:a 1]
      (find {:a 1} :b) nil
      (find {nil 1} nil) [nil 1]

      (find {:a 1 :b 2} :a) [:a 1]
      (find {:a 1 :b 2} :b) [:b 2]
      (find {:a 1 :b 2} :c) nil

      (find {} nil) nil
      (find {:a 1} nil) nil
      (find {:a 1 :b 2} nil) nil ))


(deftest test-contains?
  ; contains? is designed to work preferably on maps and sets
  (are [x y] (= x y)
      (contains? {} :a) false
      (contains? {} nil) false

      (contains? {:a 1} :a) true
      (contains? {:a 1} :b) false
      (contains? {:a 1} nil) false
      (contains? {nil 1} nil) true

      (contains? {:a 1 :b 2} :a) true
      (contains? {:a 1 :b 2} :b) true
      (contains? {:a 1 :b 2} :c) false
      (contains? {:a 1 :b 2} nil) false

      ; sets
      (contains? #{} 1) false
      (contains? #{} nil) false

      (contains? #{1} 1) true
      (contains? #{1} 2) false
      (contains? #{1} nil) false

      (contains? #{1 2 3} 1) true
      (contains? #{1 2 3} 3) true
      (contains? #{1 2 3} 10) false
      (contains? #{1 2 3} nil) false)

  ; contains? also works on java.util.Map and java.util.Set.
  (are [x y] (= x y)
      (contains? (java.util.HashMap. {}) :a) false
      (contains? (java.util.HashMap. {}) nil) false

      (contains? (java.util.HashMap. {:a 1}) :a) true
      (contains? (java.util.HashMap. {:a 1}) :b) false
      (contains? (java.util.HashMap. {:a 1}) nil) false

      (contains? (java.util.HashMap. {:a 1 :b 2}) :a) true
      (contains? (java.util.HashMap. {:a 1 :b 2}) :b) true
      (contains? (java.util.HashMap. {:a 1 :b 2}) :c) false
      (contains? (java.util.HashMap. {:a 1 :b 2}) nil) false

      ; sets
      (contains? (java.util.HashSet. #{}) 1) false
      (contains? (java.util.HashSet. #{}) nil) false

      (contains? (java.util.HashSet. #{1}) 1) true
      (contains? (java.util.HashSet. #{1}) 2) false
      (contains? (java.util.HashSet. #{1}) nil) false

      (contains? (java.util.HashSet. #{1 2 3}) 1) true
      (contains? (java.util.HashSet. #{1 2 3}) 3) true
      (contains? (java.util.HashSet. #{1 2 3}) 10) false
      (contains? (java.util.HashSet. #{1 2 3}) nil) false)

  ; numerically indexed collections (e.g. vectors and Java arrays)
  ; => test if the numeric key is WITHIN THE RANGE OF INDEXES
  (are [x y] (= x y)
      (contains? [] 0) false
      (contains? [] -1) false
      (contains? [] 1) false

      (contains? [1] 0) true
      (contains? [1] -1) false
      (contains? [1] 1) false

      (contains? [1 2 3] 0) true
      (contains? [1 2 3] 2) true
      (contains? [1 2 3] 3) false
      (contains? [1 2 3] -1) false

      ; arrays
      (contains? (into-array []) 0) false
      (contains? (into-array []) -1) false
      (contains? (into-array []) 1) false

      (contains? (into-array [1]) 0) true
      (contains? (into-array [1]) -1) false
      (contains? (into-array [1]) 1) false

      (contains? (into-array [1 2 3]) 0) true
      (contains? (into-array [1 2 3]) 2) true
      (contains? (into-array [1 2 3]) 3) false
      (contains? (into-array [1 2 3]) -1) false)

  ; 'contains?' will not operate on non-associative things
  (are [x]  (is (thrown? Exception (contains? x 1)))
       '(1 2 3)
       3))


(deftest test-keys
  (are [x y] (= x y)      ; other than map data structures
      (keys ()) nil
      (keys []) nil
      (keys #{}) nil
      (keys "") nil )

  (are [x y] (= x y)
      ; (class {:a 1}) => clojure.lang.PersistentArrayMap
      (keys {}) nil
      (keys {:a 1}) '(:a)
      (keys {nil 1}) '(nil)
      (diff (keys {:a 1 :b 2}) '(:a :b)) nil              ; (keys {:a 1 :b 2}) '(:a :b)

      ; (class (sorted-map :a 1)) => clojure.lang.PersistentTreeMap
      (keys (sorted-map)) nil
      (keys (sorted-map :a 1)) '(:a)
      (diff (keys (sorted-map :a 1 :b 2)) '(:a :b)) nil   ; (keys (sorted-map :a 1 :b 2)) '(:a :b)

      ; (class (hash-map :a 1)) => clojure.lang.PersistentHashMap
      (keys (hash-map)) nil
      (keys (hash-map :a 1)) '(:a)
      (diff (keys (hash-map :a 1 :b 2)) '(:a :b)) nil )   ; (keys (hash-map :a 1 :b 2)) '(:a :b)

  (let [m {:a 1 :b 2}
        k (keys m)]
    (is (= {:hi :there} (meta (with-meta k {:hi :there}))))))


(deftest test-vals
  (are [x y] (= x y)      ; other than map data structures
      (vals ()) nil
      (vals []) nil
      (vals #{}) nil
      (vals "") nil )

  (are [x y] (= x y)
      ; (class {:a 1}) => clojure.lang.PersistentArrayMap
      (vals {}) nil
      (vals {:a 1}) '(1)
      (vals {nil 1}) '(1)
      (diff (vals {:a 1 :b 2}) '(1 2)) nil              ; (vals {:a 1 :b 2}) '(1 2)

      ; (class (sorted-map :a 1)) => clojure.lang.PersistentTreeMap
      (vals (sorted-map)) nil
      (vals (sorted-map :a 1)) '(1)
      (diff (vals (sorted-map :a 1 :b 2)) '(1 2)) nil   ; (vals (sorted-map :a 1 :b 2)) '(1 2)

      ; (class (hash-map :a 1)) => clojure.lang.PersistentHashMap
      (vals (hash-map)) nil
      (vals (hash-map :a 1)) '(1)
      (diff (vals (hash-map :a 1 :b 2)) '(1 2)) nil )   ; (vals (hash-map :a 1 :b 2)) '(1 2)

  (let [m {:a 1 :b 2}
        v (vals m)]
    (is (= {:hi :there} (meta (with-meta v {:hi :there}))))))


(deftest test-sorted-map-keys
  (is (thrown? ClassCastException (sorted-map () 1)))
  (is (thrown? ClassCastException (sorted-map #{} 1)))
  (is (thrown? ClassCastException (sorted-map {} 1)))

  (is (thrown? ClassCastException (assoc (sorted-map) () 1)))
  (is (thrown? ClassCastException (assoc (sorted-map) #{} 1)))
  (is (thrown? ClassCastException (assoc (sorted-map) {} 1)))

  ;; doesn't throw
  (let [cmp #(compare (count %1) (count %2))]
    (assoc (sorted-map-by cmp) () 1)
    (assoc (sorted-map-by cmp) #{} 1)
    (assoc (sorted-map-by cmp) {} 1)))


(deftest test-key
  (are [x]  (= (key (first (hash-map x :value))) x)
      nil
      false true
      0 42
      0.0 3.14
      2/3
      0M 1M
      \c
      "" "abc"
      'sym
      :kw
      () '(1 2)
      [] [1 2]
      {} {:a 1 :b 2}
      #{} #{1 2} ))


(deftest test-val
  (are [x]  (= (val (first (hash-map :key x))) x)
      nil
      false true
      0 42
      0.0 3.14
      2/3
      0M 1M
      \c
      "" "abc"
      'sym
      :kw
      () '(1 2)
      [] [1 2]
      {} {:a 1 :b 2}
      #{} #{1 2} ))

(deftest test-get
  (let [m {:a 1, :b 2, :c {:d 3, :e 4}, :f nil, :g false, nil {:h 5}}]
    (is (thrown? IllegalArgumentException (get-in {:a 1} 5)))
    (are [x y] (= x y)
         (get m :a) 1
         (get m :e) nil
         (get m :e 0) 0
         (get m nil) {:h 5}
         (get m :b 0) 2
         (get m :f 0) nil

         (get-in m [:c :e]) 4
         (get-in m '(:c :e)) 4
         (get-in m [:c :x]) nil
         (get-in m [:f]) nil
         (get-in m [:g]) false
         (get-in m [:h]) nil
         (get-in m []) m
         (get-in m nil) m

         (get-in m [:c :e] 0) 4
         (get-in m '(:c :e) 0) 4
         (get-in m [:c :x] 0) 0
         (get-in m [:b] 0) 2
         (get-in m [:f] 0) nil
         (get-in m [:g] 0) false
         (get-in m [:h] 0) 0
         (get-in m [:x :y] {:y 1}) {:y 1}
         (get-in m [] 0) m
         (get-in m nil 0) m)))

(deftest test-req!
  (let [m {:a 1, :b 2, :f nil, :g false, nil "nil"}]
    (is (thrown? Exception (req! m :e)))
    (are [x y] (= x y)
         (req! m :a)  1
         (req! m nil) "nil"
         (req! m :b)  2
         (req! m :f)  nil)))

(deftest test-select-keys
  (are [x y] (= x y)
       (select-keys {:a 1 :b 2 :c nil} [:a :c :d]) {:a 1 :c nil}
       (select-keys nil [:a]) {}
       (select-keys #{:a :b} [:a :c]) {:a :a}))

(deftest test-nested-map-destructuring
  (let [sample-map {:a 1 :b {:a 2}}
        {ao1 :a {ai1 :a} :b} sample-map
        {ao2 :a {ai2 :a :as m1} :b :as m2} sample-map
        {ao3 :a {ai3 :a :as m} :b :as m} sample-map
        {{ai4 :a :as m} :b ao4 :a :as m} sample-map]
    (are [i o] (and (= i 2)
                    (= o 1))
         ai1 ao1
         ai2 ao2
         ai3 ao3
         ai4 ao4)))

(deftest test-map-entry?
  (testing "map-entry? = false"
    (are [entry]
      (false? (map-entry? entry))
      nil 5 #{1 2} '(1 2) {:a 1} [] [0] [1 2 3]))
  (testing "map-entry? = true"
    (are [entry]
      (true? (map-entry? entry))
      (first (doto (java.util.HashMap.) (.put "x" 1))))))

;; *** Sets ***

(deftest test-hash-set
  (are [x] (set? x)
      #{}
      #{1 2}
      (hash-set)
      (hash-set 1 2) )

  ; order isn't important
  (are [x y] (= x y)
      #{1 2} #{2 1}
      #{3 1 2} #{1 2 3}
      (hash-set 1 2) (hash-set 2 1)
      (hash-set 3 1 2) (hash-set 1 2 3) )


  (are [x y] (= x y)
      ; equal classes
      (class #{}) (class (hash-set))
      (class #{1 2}) (class (hash-set 1 2))

      ; creating
      (hash-set) #{}
      (hash-set 1) #{1}
      (hash-set 1 2) #{1 2}

      ; nesting
      (hash-set 1 (hash-set 2 3) (hash-set 3 (hash-set 4 5 (hash-set 6 (hash-set 7)))))
        #{1 #{2 3} #{3 #{4 5 #{6 #{7}}}}}

      ; different data structures
      (hash-set true false nil)
        #{true false nil}
      (hash-set 1 2.5 2/3 "ab" \x 'cd :kw)
        #{1 2.5 2/3 "ab" \x 'cd :kw}
      (hash-set (list 1 2) [3 4] {:a 1 :b 2} #{:c :d})
        #{'(1 2) [3 4] {:a 1 :b 2} #{:c :d}}

      ; evaluation
      (hash-set (+ 1 2) [(+ 2 3) :a] (hash-set (* 2 3) 8))
        #{3 [5 :a] #{6 8}}

      ; special cases
      (hash-set nil) #{nil}
      (hash-set 1 nil) #{1 nil}
      (hash-set nil 2) #{nil 2}
      (hash-set #{}) #{#{}}
      (hash-set 1 #{}) #{1 #{}}
      (hash-set #{} 2) #{#{} 2}
      (hash-set (Integer. -1)) (hash-set (Long. -1))))


(deftest test-sorted-set
  ; only compatible types can be used
  (is (thrown? ClassCastException (sorted-set 1 "a")))
  (is (thrown? ClassCastException (sorted-set '(1 2) [3 4])))

  ; creates set?
  (are [x] (set? x)
       (sorted-set)
       (sorted-set 1 2) )

  ; equal and unique
  (are [x] (and (= (sorted-set x) #{x})
                (= (sorted-set x x) (sorted-set x)))
      nil
      false true
      0 42
      0.0 3.14
      2/3
      0M 1M
      \c
      "" "abc"
      'sym
      :kw
      [] [1 2]
  )
  ; cannot be cast to java.lang.Comparable
  (is (thrown? ClassCastException (sorted-set ())))
  (is (thrown? ClassCastException (sorted-set {})))
  (is (thrown? ClassCastException (sorted-set #{})))
  (is (thrown? ClassCastException (sorted-set '(1 2) '(1 2))))
  (is (thrown? ClassCastException (sorted-set {:a 1 :b 2} {:a 1 :b 2})))
  (is (thrown? ClassCastException (sorted-set #{1 2} #{1 2})))

  (are [x y] (= x y)
      ; generating
      (sorted-set) #{}
      (sorted-set 1) #{1}
      (sorted-set 1 2) #{1 2}

      ; sorting
      (seq (sorted-set 5 4 3 2 1)) '(1 2 3 4 5)

      ; special cases
      (sorted-set nil) #{nil}
      (sorted-set 1 nil) #{nil 1}
      (sorted-set nil 2) #{nil 2}
      (sorted-set []) #{[]} ))


(deftest test-sorted-set-by
  ; only compatible types can be used
  ; NB: not a ClassCastException, but a RuntimeException is thrown,
  ; requires discussion on whether this should be symmetric with test-sorted-set
  (is (thrown? Exception (sorted-set-by < 1 "a")))
  (is (thrown? Exception (sorted-set-by < '(1 2) [3 4])))

  ; creates set?
  (are [x] (set? x)
       (sorted-set-by <)
       (sorted-set-by < 1 2) )

  ; equal and unique
  (are [x] (and (= (sorted-set-by compare x) #{x})
                (= (sorted-set-by compare x x) (sorted-set-by compare x)))
      nil
      false true
      0 42
      0.0 3.14
      2/3
      0M 1M
      \c
      "" "abc"
      'sym
      :kw
      ()  ; '(1 2)
      [] [1 2]
      {}  ; {:a 1 :b 2}
      #{} ; #{1 2}
  )
  ; cannot be cast to java.lang.Comparable
  ; NB: not a ClassCastException, but a RuntimeException is thrown,
  ; requires discussion on whether this should be symmetric with test-sorted-set
  (is (thrown? Exception (sorted-set-by compare '(1 2) '(1 2))))
  (is (thrown? Exception (sorted-set-by compare {:a 1 :b 2} {:a 1 :b 2})))
  (is (thrown? Exception (sorted-set-by compare #{1 2} #{1 2})))

  (are [x y] (= x y)
      ; generating
      (sorted-set-by >) #{}
      (sorted-set-by > 1) #{1}
      (sorted-set-by > 1 2) #{1 2}

      ; sorting
      (seq (sorted-set-by < 5 4 3 2 1)) '(1 2 3 4 5)

      ; special cases
      (sorted-set-by compare nil) #{nil}
      (sorted-set-by compare 1 nil) #{nil 1}
      (sorted-set-by compare nil 2) #{nil 2}
      (sorted-set-by compare #{}) #{#{}} ))


(deftest test-set
  ; set?
  (are [x] (set? (set x))
      () '(1 2)
      [] [1 2]
      #{} #{1 2}
      {} {:a 1 :b 2}
      (into-array []) (into-array [1 2])
      "" "abc" )

  ; unique
  (are [x] (= (set [x x]) #{x})
      nil
      false true
      0 42
      0.0 3.14
      2/3
      0M 1M
      \c
      "" "abc"
      'sym
      :kw
      () '(1 2)
      [] [1 2]
      {} {:a 1 :b 2}
      #{} #{1 2} )

  ; conversion
  (are [x y] (= (set x) y)
      () #{}
      '(1 2) #{1 2}

      [] #{}
      [1 2] #{1 2}

      #{} #{}         ; identity
      #{1 2} #{1 2}   ; identity

      {} #{}
      {:a 1 :b 2} #{[:a 1] [:b 2]}

      (into-array []) #{}
      (into-array [1 2]) #{1 2}

      "" #{}
      "abc" #{\a \b \c} )

  ; get, get not-found, invoke on sets and transient sets
  (are [e enf s k] (and
                     (= e (get s k))
                     (= enf (get (transient s) k 1))
                     (= e (s k))
                     (= enf ((transient s) k 1))
                     (= e (k s))
                     (= enf (k s 1)))
    :a :a #{:a} :a
    nil 1 #{:a} :b
    nil 1 #{} :a
    nil 1 #{nil} :a))


(deftest test-disj
  ; doesn't work on lists, vectors or maps
  (is (thrown? ClassCastException (disj '(1 2) 1)))
  (is (thrown? ClassCastException (disj [1 2] 1)))
  (is (thrown? ClassCastException (disj {:a 1} :a)))

  ; identity
  (are [x] (= (disj x) x)
      nil
      #{}
      #{1 2 3}
      ; different data types
      #{nil
        false true
        0 42
        0.0 3.14
        2/3
        0M 1M
        \c
        "" "abc"
        'sym
        :kw
        [] [1 2]
        {} {:a 1 :b 2}
        #{} #{1 2}} )

  ; type identity
  (are [x] (= (class (disj x)) (class x))
      (hash-set)
      (hash-set 1 2)
      (sorted-set)
      (sorted-set 1 2) )

  (are [x y] (= x y)
      (disj nil :a) nil
      (disj nil :a :b) nil

      (disj #{} :a) #{}
      (disj #{} :a :b) #{}

      (disj #{:a} :a) #{}
      (disj #{:a} :a :b) #{}
      (disj #{:a} :c) #{:a}

      (disj #{:a :b :c :d} :a) #{:b :c :d}
      (disj #{:a :b :c :d} :a :d) #{:b :c}
      (disj #{:a :b :c :d} :a :b :c) #{:d}
      (disj #{:a :b :c :d} :d :a :c :b) #{}

      (disj #{nil} :a) #{nil}
      (disj #{nil} #{}) #{nil}
      (disj #{nil} nil) #{}

      (disj #{#{}} nil) #{#{}}
      (disj #{#{}} #{}) #{}
      (disj #{#{nil}} #{nil}) #{} ))


;; *** Queues ***

(deftest test-queues
  (let [EMPTY clojure.lang.PersistentQueue/EMPTY]
    (are [x y] (= x y)
      EMPTY EMPTY
      (into EMPTY (range 50)) (into EMPTY (range 50))
      (conj EMPTY (Long. -1)) (conj EMPTY (Integer. -1))
      (hash (conj EMPTY (Long. -1))) (hash (conj EMPTY (Integer. -1)))
      (hash [1 2 3]) (hash (conj EMPTY 1 2 3))
      (range 5) (into EMPTY (range 5))
      (range 1 6) (-> EMPTY
                    (into (range 6))
                    pop))
    (are [x y] (not= x y)
      (range 5) (into EMPTY (range 6))
      (range 6) (into EMPTY (range 5))
      (range 0 6) (-> EMPTY
                    (into (range 6))
                    pop)
      (range 1 6) (-> EMPTY
                    (into (range 7))
                    pop))))


(deftest test-duplicates
  (let [equal-sets-incl-meta (fn [s1 s2]
                               (and (= s1 s2)
                                    (let [ss1 (sort s1)
                                          ss2 (sort s2)]
                                      (every? identity
                                              (map #(and (= %1 %2)
                                                         (= (meta %1) (meta %2)))
                                                   ss1 ss2)))))
        all-equal-sets-incl-meta (fn [& ss]
                                   (every? (fn [[s1 s2]]
                                             (equal-sets-incl-meta s1 s2))
                                           (partition 2 1 ss)))
        equal-maps-incl-meta (fn [m1 m2]
                               (and (= m1 m2)
                                    (equal-sets-incl-meta (set (keys m1))
                                                          (set (keys m2)))
                                    (every? #(= (meta (m1 %)) (meta (m2 %)))
                                            (keys m1))))
        all-equal-maps-incl-meta (fn [& ms]
                                   (every? (fn [[m1 m2]]
                                             (equal-maps-incl-meta m1 m2))
                                           (partition 2 1 ms)))
        cmp-first #(> (first %1) (first %2))
        x1 (with-meta [1] {:me "x"})
        y2 (with-meta [2] {:me "y"})
        z3a (with-meta [3] {:me "z3a"})
        z3b (with-meta [3] {:me "z3b"})
        v4a (with-meta [4] {:me "v4a"})
        v4b (with-meta [4] {:me "v4b"})
        v4c (with-meta [4] {:me "v4c"})
        w5a (with-meta [5] {:me "w5a"})
        w5b (with-meta [5] {:me "w5b"})
        w5c (with-meta [5] {:me "w5c"})]

    ;; Sets
    (is (thrown? IllegalArgumentException
                 (read-string "#{1 2 3 4 1 5}")))
    ;; If there are duplicate items when doing (conj #{} x1 x2 ...),
    ;; the behavior is that the metadata of the first item is kept.
    (are [s x] (all-equal-sets-incl-meta s
                                         (apply conj #{} x)
                                         (set x)
                                         (apply hash-set x)
                                         (apply sorted-set x)
                                         (apply sorted-set-by cmp-first x))
      #{x1 y2} [x1 y2]
      #{x1 z3a} [x1 z3a z3b]
      #{w5b}    [w5b w5a w5c]
      #{z3a x1} [z3a z3b x1])

    ;; Maps
    (is (thrown? IllegalArgumentException
                 (read-string "{:a 1, :b 2, :a -1, :c 3}")))
    ;; If there are duplicate keys when doing (assoc {} k1 v1 k2 v2
    ;; ...), the behavior is that the metadata of the first duplicate
    ;; key is kept, but mapped to the last value with an equal key
    ;; (where metadata of keys are not compared).
    (are [h x] (all-equal-maps-incl-meta h
                                         (apply assoc {} x)
                                         (apply hash-map x)
                                         (apply sorted-map x)
                                         (apply sorted-map-by cmp-first x)
                                         (apply array-map x))
      {x1 2, z3a 4} [x1 2, z3a 4]
      {x1 2, z3a 5} [x1 2, z3a 4, z3b 5]
      {z3a 5}       [z3a 2, z3a 4, z3b 5]
      {z3b 4, x1 5} [z3b 2, z3a 4, x1 5]
      {z3b v4b, x1 5} [z3b v4a, z3a v4b, x1 5]
      {x1 v4a, w5a v4c, v4a z3b, y2 2} [x1 v4a, w5a v4a, w5b v4b,
                                        v4a z3a, y2 2, v4b z3b, w5c v4c])))

(deftest test-array-map-arity
  (is (thrown? IllegalArgumentException
               (array-map 1 2 3))))

(deftest test-assoc
  (are [x y] (= x y)
       [4] (assoc [] 0 4)
       [5 -7] (assoc [] 0 5 1 -7)
       {:a 1} (assoc {} :a 1)
       {nil 1} (assoc {} nil 1)
       {:a 2 :b -2} (assoc {} :b -2 :a 2))
  (is (thrown? IllegalArgumentException (assoc [] 0 5 1)))
  (is (thrown? IllegalArgumentException (assoc {} :b -2 :a))))

(deftest test-assoc-some
  (testing "if v is nil, assoc-some returns the input map (identical)"
    (doseq [m [nil {} {:x 1}]]
      (is (identical? m (assoc-some m :a nil)))
      (is (identical? m (assoc-some m :a nil :b nil :c nil)))))
  (testing "if v is not nil, result is same as assoc"
    (doseq [m [nil {} {:x 1}]
            kvs [[:a 1] [:a false] [:a 1 :b 2] [:a 1 :b 2 :c 3]]]
      (is (= (apply assoc m kvs) (apply assoc-some m kvs)))))
  (testing "mix of nil and non-nil vs"
    (is (= {:x 1 :a 1 :d false} (assoc-some {:x 1} :a 1 :b nil :c nil :d false)))))

(deftest test-merge-deep
  ;; 0 arity
  (is (nil? (merge-deep)))

  ;; 1 arity
  (is (nil? (merge-deep nil)))
  (is (= {:a 1} (merge-deep {:a 1})))

  ;; 2 arity
  (are [expected x y] (= expected (merge-deep x y))
    nil nil nil
    {} {} nil
    {} nil {}
    ;; latter value wins at same key if not both maps
    {:a 1} {:a 1} nil ;; non-map + missing
    {:a 1} nil {:a 1} ;; missing + non-map
    {:a nil} {:a 1} {:a nil} ;; non-map + nil
    {:a 1} {:a nil} {:a 1} ;; nil + non-map
    {:a 2} {:a 1} {:a 2} ;; non-map + non-map
    {:a {:x 1}} nil {:a {:x 1}} ;; missing + map
    {:a {:x 1}} {:a {:x 1}} nil ;; map + missing
    {:a {:x 1}} {:a nil} {:a {:x 1}} ;; nil + map
    {:a nil} {:a {:x 1}} {:a nil} ;; map + nil
    {:a {:x 2}} {:a {:x 1}} {:a {:x 2}} ;; map + map
    ;; more nesting
    {:a {:b {:c 2}}} {:a {:b {:c 1}}} {:a {:b {:c 2}}}
    ;; vector is associative, but not a map - first arg dominates
    [:c :d] [:a :b] {0 :c 1 :d}
    {0 :a 1 :b} {0 :c 1 :d} [:a :b])

  ;; 3 arity
  (are [expected x y z] (= expected (merge-deep x y z))
    nil nil nil nil
    {} {} nil nil
    ;; missing
    {:a 3} nil {:a 2} {:a 3}
    {:a 3} {:a 1} nil {:a 3}
    {:a 2} {:a 1} {:a 2} nil
    ;; nil
    {:a 3} {:a nil} {:a 2} {:a 3}
    {:a nil} {:a 1} {:a 2} {:a nil}
    ;; non-maps
    {:a 3} {:a 1} {:a 2} {:a 3}
    ;; mix - last wins
    {:a nil} {:a 1} {:a {:x 1}} {:a nil}
    ;; maps
    {:a {:x 3}} {:a {:x 1}} {:a {:x 2}} {:a {:x 3}}))

(deftest test-merge-deep-with
  (are [expected x y] (= expected (merge-deep-with vector x y))
    {:a nil} nil {:a nil}
    {:a 1} nil {:a 1}
    {:a [1 nil]} {:a 1} {:a nil}
    {:a [1 2]} {:a 1} {:a 2})
  (let [vectorizer (fn [x y] (if (vector? x) (conj x y) [x y]))]
    (are [expected x y z] (= expected (merge-deep-with vectorizer x y z))
      {:a [1 2 3]} {:a 1} {:a 2} {:a 3}
      {:a [1 2]} {:a 1} {:a 2} nil)))

(deftest test-merge
  (testing "`nil` and empty map behavior"
    (is (nil? (merge)))
    (is (nil? (merge nil)))
    (is (nil? (merge nil nil)))
    (is (nil? (merge nil nil nil)))
    (is (= {} (merge {})))
    (is (= {} (merge {} nil)))
    (is (= {} (merge nil {})))
    (is (= {} (merge nil {} nil)))
    (is (= {[2 3] :foo} (merge {[2 3] :foo} nil {})))
    (is (= {1 11} (merge {1 11} {} nil))))
  (testing "lattermost mapping wins"
    (is (= {:a "aaaaa"} (merge {:a "a"} {:a "aaaaa"})))
    (is (= {:a "a" :b "b"} (merge {:a "aaaa"} {:a "a" :b "b"})))
    (is (= {:a "a" :b "b"} (merge {:a "aaaa"}
                             {:a "a" :b "bbbb"}
                             {:a "a" :b "b"})))
    (is (= {:a nil :b "b" :c "c"} (merge {:a "aaaa"}
                                    {:a "a" :b "bbbb" :c "c"}
                                    {:a nil :b "b"})))
    (is (= {:x 1 :y 10 :z 100} (merge {:x 1 :y 5555}
                                 {:y 10 :z 100}))))
  (testing "nested maps are replaced, not 'deep-merged'"
    (is (= {:ceo {:name "Alice"},
            :cto {:name "Brenda"}}
          (merge {:ceo {:salary 1000000}} ; salary values are overwritten
            {:cto {:salary  500000}}
            {:ceo {:name "Alice"}}
            {:cto {:name "Brenda"}}))))
  (testing "non-map values in position 2 throw"
    (are [b] (is (thrown? Exception (apply merge {} b)))
      [1]
      [1 2]
      [:foo]
      ["str"])))

(defn is-same-collection [a b]
  (let [msg (format "(class a)=%s (class b)=%s a=%s b=%s"
                    (.getName (class a)) (.getName (class b)) a b)]
    (is (= (count a) (count b)) msg)
    (when (instance? Collection a)
      (is (= (count a) (.size a)) msg))
    (when (instance? Collection b)
      (is (= (count b) (.size b)) msg))
    (is (= a b) msg)
    (is (= b a) msg)
    (is (.equals ^Object a b) msg)
    (is (.equals ^Object b a) msg)
    (is (= (hash a) (hash b)) msg)
    (is (= (.hashCode ^Object a) (.hashCode ^Object b)) msg)))

(deftest ordered-collection-equality-test
  (let [empty-colls [ []
                      '()
                      (lazy-seq)
                      clojure.lang.PersistentQueue/EMPTY
                      (vector-of :long) ]]
    (doseq [c1 empty-colls, c2 empty-colls]
      (is-same-collection c1 c2)))
  (let [colls1 [ [-3 :a "7th"]
                 '(-3 :a "7th")
                 (lazy-seq (cons -3
                   (lazy-seq (cons :a
                     (lazy-seq (cons "7th" nil))))))
                 (into clojure.lang.PersistentQueue/EMPTY
                       [-3 :a "7th"])
                 (sequence (map identity) [-3 :a "7th"]) ]]
    (doseq [c1 colls1, c2 colls1]
      (is-same-collection c1 c2)))
  (let [long-colls [ [2 3 4]
                     '(2 3 4)
                     (vector-of :long 2 3 4)
                     (seq (vector-of :long 2 3 4))
                     (range 2 5)]]
    (doseq [c1 long-colls, c2 long-colls]
      (is-same-collection c1 c2))))

(defn case-indendent-string-cmp [s1 s2]
  (compare (string/lower-case s1) (string/lower-case s2)))

(deftest set-equality-test
  (let [empty-sets [ #{}
                     (hash-set)
                     (sorted-set)
                     (sorted-set-by case-indendent-string-cmp) ]]
    (doseq [s1 empty-sets, s2 empty-sets]
      (is-same-collection s1 s2)))
  (let [sets1 [ #{"Banana" "apple" "7th"}
                (hash-set "Banana" "apple" "7th")
                (sorted-set "Banana" "apple" "7th")
                (sorted-set-by case-indendent-string-cmp "Banana" "apple" "7th") ]]
    (doseq [s1 sets1, s2 sets1]
      (is-same-collection s1 s2))))

(deftest map-equality-test
  (let [empty-maps [ {}
                     (hash-map)
                     (array-map)
                     (sorted-map)
                     (sorted-map-by case-indendent-string-cmp) ]]
    (doseq [m1 empty-maps, m2 empty-maps]
      (is-same-collection m1 m2)))
  (let [maps1 [ {"Banana" "like", "apple" "love", "7th" "indifferent"}
                (hash-map "Banana" "like", "apple" "love", "7th" "indifferent")
                (array-map "Banana" "like", "apple" "love", "7th" "indifferent")
                (sorted-map "Banana" "like", "apple" "love", "7th" "indifferent")
                (sorted-map-by case-indendent-string-cmp
                               "Banana" "like", "apple" "love", "7th" "indifferent") ]]
    (doseq [m1 maps1, m2 maps1]
      (is-same-collection m1 m2))))

;; *** Collection hashes ***
;; See: http://clojure.org/data_structures#hash

(defn hash-ordered [collection]
  (-> (reduce (fn [acc e] (unchecked-add-int (unchecked-multiply-int 31 acc) (hash e)))
              1
              collection)
      (mix-collection-hash (count collection))))

(defn hash-unordered [collection]
  (-> (reduce unchecked-add-int 0 (map hash collection))
      (mix-collection-hash (count collection))))

(defn gen-elements
  []
  (gen/vec gen/anything))

(defspec ordered-collection-hashes-match
  identity
  [^{:tag clojure.test-clojure.data-structures/gen-elements} elem]
  (let [v (vec elem)
        l (apply list elem)]
    (is (= (hash v)
           (hash l)
           (hash (map identity elem))
           (hash-ordered elem)))))

(defspec unordered-set-hashes-match
  identity
  [^{:tag clojure.test-clojure.data-structures/gen-elements} elem]
  (let [unique-elem (distinct elem)
        s (into #{} unique-elem)]
    (is (= (hash s)
           (hash-unordered unique-elem)))))

(deftest ireduce-reduced
  (let [f (fn [_ a] (if (= a 5) (reduced "foo")))]
    (is (= "foo" (.reduce ^clojure.lang.IReduce (list 1 2 3 4 5) f)))
    (is (= "foo" (.reduce ^clojure.lang.IReduce (seq (long-array [1 2 3 4 5])) f)))))

(defn seq-iter-match
  [^clojure.lang.Seqable seqable ^Iterable iterable]
  (if (nil? iterable)
    (when (not (nil? (seq seqable)))
      (throw (ex-info "Null iterable but seq has elements"
                      {:pos 0 :seqable seqable :iterable iterable})))
    (let [i (.iterator iterable)]
      (loop [s (seq seqable)
             n 0]
        (if (seq s)
          (do
            (when-not (.hasNext i)
              (throw (ex-info "Iterator exhausted before seq"
                              {:pos n :seqable seqable :iterable iterable})))
              (when-not (= (.next i) (first s))
                (throw (ex-info "Iterator and seq did not match"
                                {:pos n :seqable seqable :iterable iterable})))
                (recur (rest s) (inc n)))
          (when (.hasNext i)
            (throw (ex-info "Seq exhausted before iterator"
                            {:pos n :seqable seqable :iterable iterable}))))))))

(deftest test-seq-iter-match
  (let [maps (mapcat #(vector (apply array-map %)
                              (apply hash-map %)
                              (apply sorted-map %))
                     [[] [nil 1] [nil 1 2 3] [1 2 3 4]])]
    (doseq [m maps]
      (seq-iter-match m m)
      (seq-iter-match (keys m) (keys m))
      (seq-iter-match (vals m) (vals m))
      (seq-iter-match (rest (keys m)) (rest (keys m)))
      (seq-iter-match (rest (vals m)) (rest (vals m))))))

(defn gen-map
  []
  (gen/hash-map (rand-nth cgen/ednable-scalars) (rand-nth cgen/ednable-scalars)))

(defspec seq-and-iter-match-for-maps
  identity
  [^{:tag clojure.test-clojure.data-structures/gen-map} m]
  (seq-iter-match m m))

(defn gen-set
  []
  (gen/set (rand-nth cgen/ednable-scalars)))

(defspec seq-and-iter-match-for-sets
  identity
  [^{:tag clojure.test-clojure.data-structures/gen-set} s]
  (seq-iter-match s s))

(defn gen-queue
  []
  (into clojure.lang.PersistentQueue/EMPTY
        (gen/vec (rand-nth cgen/ednable-scalars))))

(defspec seq-and-iter-match-for-queues
  identity
  [^{:tag clojure.test-clojure.data-structures/gen-queue} q]
  (seq-iter-match q q))

(defrecord Rec [a b])

(defn gen-record
  []
  (let [r (->Rec (gen/int) (gen/int))]
       (gen/one-of r
                   (merge r (gen-map)))))

(defspec seq-and-iter-match-for-records
         identity
         [^{:tag clojure.test-clojure.data-structures/gen-record} r]
         (seq-iter-match r r))

(defspec seq-and-iter-match-for-keys
         identity
         [^{:tag clojure.test-clojure.data-structures/gen-map} m]
         (seq-iter-match (keys m) (keys m)))

(defspec seq-and-iter-match-for-vals
         identity
         [^{:tag clojure.test-clojure.data-structures/gen-map} m]
         (seq-iter-match (vals m) (vals m)))

(defstruct test-struct :a :b)

(defn gen-struct
  []
  (let [s (struct test-struct (gen/int) (gen/int))]
    (gen/one-of s
                (assoc s (rand-nth cgen/ednable-scalars) (rand-nth cgen/ednable-scalars)))))

(defspec seq-and-iter-match-for-structs
         identity
         [^{:tag clojure.test-clojure.data-structures/gen-struct} s]
         (seq-iter-match s s))

(deftest record-hashing
  (let [r (->Rec 1 1)
        _ (hash r)
        r2 (assoc r :c 2)]
    (is (= (hash (->Rec 1 1)) (hash r)))
    (is (= (hash r) (hash (with-meta r {:foo 2}))))
    (is (not= (hash (->Rec 1 1)) (hash (assoc (->Rec 1 1) :a 2))))
    (is (not= (hash (->Rec 1 1)) (hash r2)))
    (is (not= (hash (->Rec 1 1)) (hash (assoc r :a 2))))
    (is (= (hash (->Rec 1 1)) (hash (assoc r :a 1))))
    (is (= (hash (->Rec 1 1)) (hash (dissoc r2 :c))))
    (is (= (hash (->Rec 1 1)) (hash (dissoc (assoc r :c 1) :c))))))

(deftest singleton-map-in-destructure-context
  (let [sample-map {:a 1 :b 2}
        {:keys [a] :as m1} (list sample-map)]
    (is (= m1 sample-map))
    (is (= a 1))))

(deftest trailing-map-destructuring
  (let [sample-map {:a 1 :b 2}
        add  (fn [& {:keys [a b]}] (+ a b))
        addn (fn [n & {:keys [a b]}] (+ n a b))]
    (testing "that kwargs are applied properly given a map in place of the key/val pairs"
      (is (= 3 (add  :a 1 :b 2)))
      (is (= 3 (add  {:a 1 :b 2})))
      (is (= 13 (addn 10 :a 1 :b 2)))
      (is (= 13 (addn 10 {:a 1 :b 2})))
      (is (= 103 ((partial addn 100) :a 1 {:b 2})))
      (is (= 103 ((partial addn 100 :a 1) {:b 2})))
      (is (= 107 ((partial addn 100 :a 1) {:a 5 :b 2}))))
    (testing "built maps"
      (let [{:as m1} (list :a 1 :b 2)
            {:as m2} (list :a 1 :b 2 {:c 3})
            {:as m3} (list :a 1 :b 2 {:a 0})
            {:keys [a4] :as m4} (list nil)]
        (= m1 {:a 1 :b 2})
        (= m2 {:a 1 :b 2 :c 3})
        (= m3 {:a 0 :b 2})
        (= m1 (seq-to-map-for-destructuring (list :a 1 :b 2)))
        (= m2 (seq-to-map-for-destructuring (list :a 1 :b 2 {:c 3})))
        (= m3 (seq-to-map-for-destructuring (list :a 1 :b 2 {:a 0})))
        (= a4 nil)))))

(deftest keys-bang
  (let [sample-map {:a 1 :b 2}]
    (testing ":keys! happy path, binds and throws when key missing"
      (is (= 1 (let [{:keys! [a b]} sample-map] a)))
      (is (thrown? Exception (let [{:keys! [a b]} {:a 1}] a))))
    (testing ":keys! with & bind and don't bind"
      (is (= 1 (let [{:keys! [a & :b]} sample-map] a)))
      (is (thrown? Exception (let [{:keys! [a & :b]} {:a 1}] a))))
    (testing "nested maps with :keys! &"
      (let [sample-map {:a 1 :b {:a 2 :b 3 :c 4 :d 42}}
            {a :a {aa :a :as m :keys! [b c & :d]} :b} sample-map]
        (is (= m (:b sample-map)))
        (is (= a 1))
        (is (= aa 2))
        (is (= b 3))
        (is (= c 4))
        (is (thrown? Exception (let [{a :a {aa :a :as m :keys! [b c & :d :e]} :b} sample-map] a)))
        (is (thrown? Exception (let [{a :a {aa :a :as m :keys! [b c & :d]} :b} (update sample-map :b dissoc :c)] a)))))
    (testing "a broad range of qualified names/declarators with :keys! &"
      (let [sample-map {:foo/a 1 :b 2 :foo/c 3}
            {:keys! [foo/a & :b]} sample-map
            {:keys! [b & :foo/c]} sample-map
            sample-map2 {:foo/aa 1 :bb 2 :foo/cc 3}
            {:foo/keys! [aa & :foo/cc]} sample-map2]
        (is (= a 1))
        (is (= b 2))
        (is (thrown? Exception (let [{:keys! [b & :foo/c]} (dissoc sample-map :b)] b)))
        (is (thrown? Exception (let [{:keys! [b & :foo/c]} (dissoc sample-map :foo/c)] b)))
        (is (= 1 (let [{:foo/keys! [aa & :bb]} (assoc sample-map2 :foo/bb 42)] aa)))
        (is (= aa 1))
        (is (= 1 (let [{:keys! [::a & ::b]} {::a 1 , ::b 2}] a)))))
    (testing "that right of & is unbound (compile-time errors)"
      (is (thrown? Exception (eval '(let [{:keys! [a & :b]} sample-map] b))))
      (is (thrown? Exception (eval '(let [{a :a {aa :a :as m :keys [b c & :e]} :b} sample-map] e))))
      (is (thrown? Exception (eval '(let [{:keys! [foo/a & :foo/c]} sample-map] c))))
      (let [sample-map2 {:foo/aa 1 :bb 2 :foo/cc 3}]
        (is (thrown? Exception (eval '(let [{:foo/keys! [foo/aa & :foo/cc]} sample-map2] cc))))))))

(deftest syms-bang
  (let [sample-map '{a 1 b 2}]
    (testing ":syms! happy path, binds and throws when key missing"
      (is (= 1 (let [{:syms! [a b]} sample-map] a)))
      (is (thrown? Exception (let [{:syms! [a b]} {:a 1}] a))))
    (testing ":syms! with & bind and don't bind"
      (is (= 1 (let [{:syms! [a & 'b]} sample-map] a)))
      (is (thrown? Exception (let [{:syms! [a & 'b]} {:a 1}] a))))
    (testing "nested maps with :syms! &"
      (let [sample-map '{a 1 b {a 2 b 3 c 4 d 42}}
            {a 'a {aa 'a :as m :syms! [b c & 'd]} 'b} sample-map]
        (is (= m ('b sample-map)))
        (is (= a 1))
        (is (= aa 2))
        (is (= b 3))
        (is (= c 4))
        (is (thrown? Exception (let [{a 'a {aa :a :as m :syms! [b c & 'd 'e]} 'b} sample-map] a)))
        (is (thrown? Exception (let [{a 'a {aa :a :as m :syms! [b c & 'd]} 'b} (update sample-map 'b dissoc 'c)] a)))))
    (testing "a broad range of qualified names/declarators with :syms! &"
      (let [sample-map '{foo/a 1 b 2 foo/c 3}
            {:syms! [foo/a & 'b]} sample-map
            {:syms! [b & 'foo/c]} sample-map
            sample-map2 '{foo/aa 1 bb 2 foo/cc 3}
            {:foo/syms! [aa & 'foo/cc]} sample-map2]
        (is (= a 1))
        (is (= b 2))
        (is (thrown? Exception (let [{:syms! [b & 'foo/c]} (dissoc sample-map 'b)] b)))
        (is (thrown? Exception (let [{:syms! [b & 'foo/c]} (dissoc sample-map 'foo/c)] b)))
        (is (= aa 1))
        (is (= 1 (let [{:foo/syms! [aa & 'bb]} sample-map2] aa)))))
    (testing "that right of & is unbound (compile-time errors)"
      (is (thrown? Exception (eval '(let [{:syms! [a & 'b]} sample-map] b))))
      (is (thrown? Exception (eval '(let [{a a {aa a :as m :syms [b c & 'e]} :b} sample-map] e))))
      (is (thrown? Exception (eval '(let [{:syms! [foo/a & 'foo/c]} sample-map] c))))
      (let [sample-map2 '{foo/aa 1 bb 2 foo/cc 3}]
        (is (thrown? Exception (eval '(let [{:foo/syms! [foo/aa & 'foo/cc]} sample-map2] cc))))))))

(deftest strs-bang
  (let [sample-map {"a" 1 "b" 2}]
    (testing ":strs! happy path, binds and throws when key missing"
      (is (= 1 (let [{:strs! [a b]} sample-map] a)))
      (is (thrown? Exception (let [{:strs! [a b]} {:a 1}] a))))
    (testing ":strs! with & bind and don't bind"
      (is (= 1 (let [{:strs! [a & "b"]} sample-map] a)))
      (is (thrown? Exception (let [{:strs! [a & "b"]} {:a 1}] a))))
    (testing "nested maps with :strs! &"
      (let [sample-map {"a" 1 "b" {"a" 2 "b" 3 "c" 4 "d" 42}}
            {a "a" {aa "a" :as m :strs! [b c & "d"]} "b"} sample-map]
        (is (= m (get sample-map "b")))
        (is (= a 1))
        (is (= aa 2))
        (is (= b 3))
        (is (= c 4))
        (is (thrown? Exception (let [{a "a" {aa "a" :as m :strs! [b c & "d" "e"]} "b"} sample-map] a)))
        (is (thrown? Exception (let [{a "a" {aa "a" :as m :strs! [b c & "d"]} "b"} (update sample-map "b" dissoc "c")] a)))))
    (testing "that right of & is unbound (compile-time errors)"
      (is (thrown? Exception (eval '(let [{:strs! [a & "b"]} sample-map] b))))
      (is (thrown? Exception (eval '(let [{a "a" {aa "a" :as m :keys [b c & "e"]} "b"} sample-map] e)))))))

(deftest missing-directive
  (let [keys-map {:a 1 :b 2 :nest {:aa 10}}
        {:keys! [a b], :missing mkeys-nil} keys-map
        {:keys! [a b c], :missing mkeys-c} keys-map
        {:keys! [a b & :c], :missing mkeys-c&} keys-map
      
        syms-map '{a 1 b 2 nest {aa 10}}
        {:syms! [a b], :missing msyms-nil} syms-map
        {:syms! [a b c], :missing msyms-c} syms-map
        {:syms! [a b & 'c], :missing msyms-c&} syms-map

        strs-map {"a" 1 "b" 2 "nest" {"aa" 10}}
        {:strs! [a b], :missing mstrs-nil} strs-map
        {:strs! [a b c], :missing mstrs-c} strs-map
        {:strs! [a b & "c"], :missing mstrs-c&} strs-map

        q-map {:foo/a 1 :b 2 :foo/c 3 ::d 4}
        {:keys! [foo/a :foo/c] :missing mq-nil} q-map
        {:keys! [b & :foo/d] :missing mq-d} q-map
        {:keys! [foo/a & :foo/d] :missing mq-d&} q-map
        {:foo/keys! [a c] :missing q-nil} q-map
        {:foo/keys! [a & :foo/d] :missing q-d} q-map
        {:foo/keys! [a & :foo/d] :missing q-d&} q-map
        {::keys! [d] :missing aq-nil} q-map]

    (testing "1-level :missing keys for keys/qkeys/syms/strs"
      (is (nil? mkeys-nil))
      (is (= mkeys-c {:c nil}))
      (is (= mkeys-c& {:c nil}))

      (is (nil? msyms-nil))
      (is (= msyms-c '{c nil}))
      (is (= msyms-c& '{c nil}))

      (is (nil? mstrs-nil))
      (is (= mstrs-c {"c" nil}))
      (is (= mstrs-c& {"c" nil}))
      
      (is (nil? mq-nil))
      (is (= mq-d #:foo{:d nil}))
      (is (= mq-d& #:foo{:d nil}))
      (is (nil? q-nil))
      (is (= q-d #:foo{:d nil}))
      (is (= q-d& #:foo{:d nil}))
      (is (nil? aq-nil)))

    (testing "required nested map that also has required keys, covering the following cases:
               - :nest is missing
               - :nest is nil
               - :nest is a map missing :x and/or :y
               - :nest is a map having everything that's required"
      (let [sample-nest {:a 0 :b 0}]
        (are [input-map expected] (= expected
                                     (let [{:keys! [a b & :nest]
                                            {:keys! [x y]} :nest
                                            :missing mkeys-missing}
                                           input-map]
                                       mkeys-missing))

          sample-nest {:nest {:x nil, :y nil}}
          
          (assoc sample-nest :nest nil) {:nest {:x nil, :y nil}}
          
          (assoc sample-nest :nest {:x 1}) {:nest {:y nil}}

          (assoc sample-nest :nest {:x 1 :y 2}) nil)))

    (testing "that a nested map required keys is captured with the outer :missing"
      (let [{:keys! [a b], {:keys! [bb]} :nest :missing mkeys-outer} keys-map]
        (is (= mkeys-outer {:nest {:bb nil}}))))))

(deftest select-directive
  (let [m {:a 1 :b 2 :c 3 :d 4
           'sa 10 'sb 20 'sc 30 'sd 40
           "stra" 100 "strb" 200 "strc" 300 "strd" 400
           :foo/x 1000 :foo/y 2000 :foo/z 3000
           ::x 10000 ::y 20000 ::z 30000
           :nested {:aa 1 'saa 10 "straa" 100}}

        {:keys [a b & :c :z]
         :keys! [d]
         :select keys-sel} m

        {:syms [sa sb & 'sc 'sz]
         :syms! [sd]
         :select syms-sel} m

        {:strs [stra strb & "strc" "strz"]
         :strs! [strd]
         :select strs-sel} m

        {:foo/keys [x & :y :zz]
         :foo/keys! [z]
         :select qkeys-sel} m

        {::keys [x & :y :zz]
         ::keys! [z]
         :select aqkeys-sel} m

        {{aa :aa saa 'saa
          :select nest-sel} :nested
         aqx ::x
         :select tl-sel} m

        {:keys! [a b & :c]
         :keys [d & :z]
         :or {}
         :select or-sel} m

        {:keys [a b c d]
         :syms [sa sb sc sd]
         :strs [stra strb strc strd]
         :foo/keys! [x y z]
         ::keys [x y z]
         nest :nested
         :as mm
         :select sel-mm} m]
    (are [expected result] (= expected result)
      keys-sel {:a 1 :b 2 :c 3 :d 4}
      syms-sel '{sa 10 sb 20 sc 30 sd 40}
      strs-sel {"stra" 100 "strb" 200 "strc" 300 "strd" 400}
      qkeys-sel #:foo{:x 1000 :y 2000 :z 3000}
      aqkeys-sel #::{:x 10000 :y 20000 :z 30000}
      nest-sel '{:aa 1, saa 10}
      tl-sel '{:nested {:aa 1, saa 10} ::x 10000}
      or-sel {:a 1 :b 2 :c 3 :d 4}
      sel-mm mm))
  (testing "base cases"
    (is (nil? (let [{{a :a} :n :select s} nil] s))
        "if you haven't supplied a map, select won't make one for no reason")

    (testing "you get what you supplied if nothing else"
      (is (= {} (let [{{a :a} :n :select s} {}] s)))
      (is (= {:n nil} (let [{{a :a} :n :select s} {:n nil}] s)))
      (is (= {:n {}} (let [{{a :a} :n :select s} {:n {}}] s))))

    (testing ":or defaults can turn nothing into something"
      (is (= {:n {:a 42}} (let [{{a :a :or {a 42}} :n :select s} nil] s)))
      (is (= {:n {:a 42}} (let [{{a :a :or {a 42}} :n :select s} {:n nil}] s))))))

(deftest select-or
  (let [sample-map {:a 1, :b 2, :c  {:aa 10 :bb 20},
                    'd 4  'e 5  'f  {'dd 40 'ee 50},
                    "g" 6 "h" 7 "i" {"gg" 60 "hh" 70},}]
    (testing "happy path"
      
      (testing ":keys + :select + :or"
        (let [{:keys [a b z & :c :d] {:keys! [aa & :bb]} :c
               :or {:d 42, z :or-z}
               :select m
               :excess excess
               :all all} sample-map]
          (is (= 1 a))
          (is (= 2 b))
          (is (= 10 aa))
          (is (= {:z :or-z, :c {:aa 10, :bb 20}, :b 2, :d 42, :a 1} m))
          (is (= all (merge-deep excess all)))))

      (testing ":syms + :select + :or"
        (let [{:syms [d e z & 'd 'f] {:syms! [dd & 'ee]} 'f
               :or {'d 42, z :or-z}
               :select m
               :excess excess
               :all all} sample-map]
          (is (= 4 d))
          (is (= 5 e))
          (is (= 40 dd))
          (is (= '{f {dd 40, ee 50}, e 5, d 4, z :or-z} m))
          (is (= all (merge-deep excess all)))))

      (testing ":strs + :select + :or"
        (let [{:strs [g h z & "d" "i"] {:strs! [gg & "hh"]} "i"
               :or {"d" 42, z :or-z}
               :select m
               :excess excess
               :all all} sample-map]
          (is (= 6 g))
          (is (= 7 h))
          (is (= 60 gg))
          (is (= {"d" 42, "z" :or-z, "i" {"gg" 60, "hh" 70}, "g" 6, "h" 7} m))
          (is (= all (merge-deep excess all)))))

      (testing "mixed things after &"
        (is (= 1 (let [{:keys [a & 'b]} {:a 1}] a)))
        (is (= 1 (let [{:keys! [a & 'b "c"]} {:a 1, 'b 2, "c" 3}] a)))))))

(deftest all-directive
  (testing "base cases"
    (testing "you get what you supplied if nothing else"
      (is (= {:a 1 :b 2 :c 3}
             (let [{:keys [a] :all m} {:a 1 :b 2 :c 3}] m)))
      (is (nil? (let [{:keys [a] :all m} nil] m)))
      (is (= {} (let [{:keys [a] :all m} {}] m)))
      (is (nil? (let [{{a :a} :n :all m} nil] m)))
      (is (= {} (let [{{a :a} :n :all m} {}] m)))
      (is (= {:n nil} (let [{{a :a} :n :all m} {:n nil}] m)))
      (is (= {:n {}} (let [{{a :a} :n :all m} {:n {}}] m)))
      (testing "with binding names"
        (is (= {:a 42} (let [{a :a :or {a 42} :all m} {}] m)))
        (is (= {:a 1 :b 2} (let [{a :a :or {a 42} :all m} {:a 1 :b 2}] m)))))
    (testing "empty :or"
      (is (nil? (let [{:keys [a] :or {} :all m} nil] m)))
      (is (= {} (let [{:keys [a] :or {} :all m} {}] m)))
      (is (= {:n {}} (let [{{a :a :or {}} :n :or {} :all m} {:n {}}] m))))
    (testing "all turns nothing into something"
      (is (= {:a 42} (let [{:keys [a] :or {a 42} :all m} nil] m)))
      (is (= {:a 42} (let [{:keys [a] :or {a 42} :all m} {}] m)))
      (is (= {:n {:a 42}} (let [{{a :a :or {a 42}} :n :all m} {:n nil}] m))))
    (testing ":or defaults must correspond to binding with :all"
      (is (thrown? Exception (eval '(let [{:keys [a] :or {a 1 z 2} :all m} {}] m))))))
  (testing ":or defaults applied in :all"
    (is (= {:a 1}       (let [{:keys [a] :or {a 42} :all m} {:a 1}] m)))
    (is (= {:n {:a 42}} (let [{{a :a :or {a 42}} :n :all m} nil] m)))
    (is (= {:n {:nn {:a 1 :b 2}}}
           (let [{{{a :a :or {a 1}} :nn :or {}} :n :or {} :all m} {:n {:nn {:b 2}}}] m)))
    (is (= [{:n1 {:a 1}, :n2 {:b 20, :c 30}} {:a 1} {:b 20 :c 30}]
           (let [{{a :a :or {a 1} :all all-n1} :n1
                  {b :b :or {b 2} :all all-n2} :n2
                  :all outer-all}
                 {:n1 {} :n2 {:b 20 :c 30}}]
             [outer-all all-n1 all-n2]))))
  (testing "paired with &"
    (is (= {:z 42 :a 1 :b 2}
           (let [{:keys [a b & :c :z] :or {:z 42} :all m} {:a 1 :b 2}] m)))
    (is (= {:z 100 :a 1 :b 2}
           (let [{:keys [a b & :c :z] :or {:z 42} :all m} {:a 1 :b 2 :z 100}] m)))
    (testing ":or defaults must correspond to binding with :all plus &"
      (is (thrown? Exception (eval '(let [{:keys [a b & :c] :or {c 42} :all m} {:a 1 :b 2}] m))))))
  (testing "combinations"
    (let [sample-map {:a 1, :b 2, :c {:aa 10},
                      'd 4, 'e 5, 'f {'dd 40},
                      "g" 6, "h" 7, "i" {"gg" 60},
                      :foo/x 1000, :foo/y 2000,
                      ::z 3000,
                      :extra 42}
          {:keys [a & :missing]
           :keys! [b]
           {:keys [aa & :bb] :or {:bb 200} :all all-c} :c
           :syms [d]
           :syms! [e]
           {:syms [dd & 'ee] :or {'ee 500} :all all-f} 'f
           :strs [g]
           :strs! [h]
           {:strs [gg & "hh"] :or {"hh" 700} :all all-i} "i"
           :foo/keys [x]
           ::keys [z]
           :or {:missing :default-missing}
           :all all-m
           :select sel-m
           :excess excess-m
           :as as-m} sample-map]

      (is (= 1 a)) (is (= 2 b))
      (is (= 4 d)) (is (= 5 e))
      (is (= 6 g)) (is (= 7 h))
      (is (= 1000 x)) (is (= 3000 z))
      (is (= {:aa 10 :bb 200} all-c))
      (is (= '{dd 40 ee 500} all-f))
      (is (= {"gg" 60 "hh" 700} all-i))
      (is (= as-m sample-map))
      (is (= all-m (merge-deep sel-m excess-m)))

      (testing ":all merges manually"
        (is (= all-m (merge sample-map
                            {:missing :default-missing
                             :c all-c
                             'f all-f
                             "i" all-i})))
        (is (contains? all-m :extra))
        (is (contains? all-m :foo/y))
        (is (= sel-m (dissoc all-m :extra :foo/y)))))))

(deftest excess
  (let [sample-map {:a 1, :b 2, :c  {:aa 10},
                    'd 4  'e 5  'f  {'dd 40 'ee 50},
                    "g" 6 "h" 7 "i" {"gg" 60 "hh" 70}}]
    (testing "happy path"
      (let [{:keys [a] :excess exa} (select-keys sample-map [:a :b :c])
            {:keys [a b c] :excess exnil} (select-keys sample-map [:a :b :c])
            {{:excess exnest :select selnest :all allnest} :c} sample-map
            {:keys [a c] :excess exkws :select selkws :all allkws} (select-keys sample-map [:a :b :c])
            {:syms [d f] :excess exsyms :select selsyms :all allsyms} (select-keys sample-map '[d e f])
            {:strs [g i] :excess exstrs :select selstrs :all allstrs} (select-keys sample-map ["g" "h" "i"])]
        (is (= {:b 2 :c {:aa 10}} exa))
        (is (= {:aa 10} exnest))
        (is (= allnest (merge-deep selnest exnest)))
        (is (= {:b 2} exkws))
        (is (= allkws (merge-deep selkws exkws)))
        (is (= '{e 5} exsyms))
        (is (= allsyms (merge-deep selsyms exsyms)))
        (is (= {"h" 7} exstrs))
        (is (= allstrs (merge-deep selstrs exstrs)))

        (testing ":excess predicative use"
          (is (nil? exnil))
          (is (nil? (let [{:excess ex} {}] ex)))
          (is (nil? (let [{:keys [a] :excess ex} nil] ex)))

          (let [{:keys [a] :excess ex-some} (select-keys sample-map [:a :b :c])
                {:keys [a b c] :excess ex-none} (assoc (select-keys sample-map [:a :b :c]) :b nil)]
            (is (some-vals ex-some))
            (is (not (some-vals ex-none)))))))

    (testing ":excess retains nil values"
      (let [{:keys [a] :excess ex-nil1} (assoc (select-keys sample-map [:a :b :c]) :b nil)
            {{:keys [aa] :excess ex-nil2} :c} (assoc-in sample-map [:c :bb] nil)]
        (is (= {:b nil :c {:aa 10}} ex-nil1))
        (is (= {:bb nil} ex-nil2))))

    (testing ":excess and :or to ensure that defaults do not show up"
      (let [{:keys [a z] :or {z 99} :excess exor :select selor :all allor}
            (select-keys sample-map [:a :b :c])]
        (is (= {:b 2 :c {:aa 10}} exor))
        (is (= allor (merge-deep selor exor)))))

    (testing "nested :excess, also with &"
      (let [{:keys [a] {:keys [aa] :excess exc} :c} sample-map
            {:keys! [a & :b :c]
             :syms! [& 'd 'e 'f]
             :strs! [&  "g" "h" "i"]
             {:keys [zz] :or {:zz 999} :excess exinner1} :c
             {:syms [yy] :or {'yy 999} :excess exinner2} 'f
             {:strs [xx] :or {"xx" 999} :excess exinner3} "i"
             :excess exouter} sample-map]
        (is (nil? exc))
        (is (= {:aa 10} exinner1))
        (is (= {'dd 40 'ee 50} exinner2))
        (is (= {"gg" 60 "hh" 70} exinner3))
        (is (= '{:c {:aa 10}, f {dd 40, ee 50}, "i" {"gg" 60, "hh" 70}} exouter))))

    (testing ":excess with namespace-qualification"
      (let [nsmap {:foo/x 1000, :foo/y 2000, ::z 3000}
            {:foo/keys [x] :excess exfoo} nsmap
            {::keys [z] :excess exauto} nsmap
            {:foo/keys [x] ::keys [z] :excess exmix} nsmap
            {:foo/keys [x y] ::keys [z] :excess exall} nsmap]
        (is (= {:foo/y 2000 ::z 3000} exfoo))
        (is (= {:foo/x 1000 :foo/y 2000} exauto))
        (is (= {:foo/y 2000} exmix))
        (is (nil? exall))))))

(deftest req!-directive
  (let [kw-map {:long-a 1 :b 2 :nested {:c 3}}
        sym-map '{long-a 1 b 2 nested {c 3}}
        str-map {"long-a" 1 "b" 2 "nested" {"c" 3}}]
    (testing "name/key binding form in :req!"
      (is (= 1 (let [{:req! {a :long-a}} kw-map] a)))
      (is (= 1 (let [{:req! {a 'long-a}} sym-map] a)))
      (is (= 1 (let [{:req! {a "long-a"}} str-map] a)))

      (is (thrown? Exception (let [{:req! {a :long-a}} {}] a)))
      (is (thrown? Exception (let [{:req! {a 'long-a}} {}] a)))
      (is (thrown? Exception (let [{:req! {a "long-a"}} {}] a))))

    (testing "destructure-form/key form in :req!"
      (is (= 3 (let [{:req! {{:keys! [c]} :nested}} kw-map] c)))
      (is (= 3 (let [{:req! {{:syms! [c]} 'nested}} sym-map] c)))
      (is (= 3 (let [{:req! {{:strs! [c]} "nested"}} str-map] c)))

      (is (thrown? Exception (let [{:req! {{:keys! [c]} :nested}} {}] c)))
      (is (thrown? Exception (let [{:req! {{:syms! [c]} 'nested}} {}] c)))
      (is (thrown? Exception (let [{:req! {{:strs! [c]} "nested"}} {}] c))))

    (testing "mixing :req! with checked and optional keys "
      (is (= [1 2 nil] (let [{:keys! [b], :keys [d], :req! {a :long-a}} kw-map] [a b d])))
      (is (= [1 2 nil] (let [{:syms! [b], :syms [d], :req! {a 'long-a}} sym-map] [a b d])))
      (is (= [1 2 nil] (let [{:strs! [b], :strs [d], :req! {a "long-a"}} str-map] [a b d]))))

    (testing ":req! with :or"
      (is (= [1 2 42] (let [{:keys! [b], :keys [d], :req! {a :long-a}, :or {d 42}} kw-map] [a b d])))
      (is (= [1 2 42] (let [{:syms! [b], :syms [d], :req! {a 'long-a}, :or {d 42}} sym-map] [a b d])))
      (is (= [1 2 42] (let [{:strs! [b], :strs [d], :req! {a "long-a"}, :or {d 42}} str-map] [a b d])))
      (is (thrown? Exception (eval '(let [{:req! {b :b}, :or {b 42}} {}] b)))))

    (testing ":req! with :missing collects"
      (is (= {:long-a nil} (let [{:req! {a :long-a}, :missing miss} {}] miss)))
      (is (= '{long-a nil} (let [{:req! {a 'long-a}, :missing miss} {}] miss)))
      (is (= {"long-a" nil} (let [{:req! {a "long-a"}, :missing miss} {}] miss)))

      (is (= {:nested {:c nil}} (let [{:req! {{:keys! [c]} :nested}, :missing miss} {}] miss)))
      (is (= '{nested {c nil}} (let [{:req! {{:syms! [c]} 'nested}, :missing miss} {}] miss)))
      (is (= {"nested" {"c" nil}} (let [{:req! {{:strs! [c]} "nested"}, :missing miss} {}] miss))))

    (testing ":req! with :select"
      (is (= {:long-a 1, :b 2, :d 42}
             (let [{:keys! [b], :keys [d], :req! {a :long-a}, :or {d 42}, :select sel} kw-map] sel)))
      (is (= '{b 2, long-a 1, d 42}
             (let [{:syms! [b], :syms [d], :req! {a 'long-a}, :or {d 42}, :select sel} sym-map] sel)))
      (is (= {"d" 42, "long-a" 1, "b" 2}
             (let [{:strs! [b], :strs [d], :req! {a "long-a"}, :or {d 42}, :select sel} str-map] sel))))

    (testing ":req! with :excess"
      (is (= {:nested {:c 3}}
             (let [{:keys! [b], :keys [d], :req! {a :long-a}, :or {d 42}, :excess exc} kw-map] exc)))
      (is (= '{nested {c 3}}
             (let [{:syms! [b], :syms [d], :req! {a 'long-a}, :or {d 42}, :excess exc} sym-map] exc)))
      (is (= {"nested" {"c" 3}}
             (let [{:strs! [b], :strs [d], :req! {a "long-a"}, :or {d 42}, :excess exc} str-map] exc))))

    (testing ":req! with :all"
      (is (= {:d 42, :long-a 1, :b 2, :nested {:c 3}}
             (let [{:keys! [b], :keys [d], :req! {a :long-a}, :or {d 42}, :all all} kw-map] all)))
      (is (= '{d 42, long-a 1, b 2, nested {c 3}}
             (let [{:syms! [b], :syms [d], :req! {a 'long-a}, :or {d 42}, :all all} sym-map] all)))
      (is (= {"d" 42, "long-a" 1, "b" 2, "nested" {"c" 3}}
             (let [{:strs! [b], :strs [d], :req! {a "long-a"}, :or {d 42}, :all all} str-map] all))))))

(deftest selector-test
  (let [sample-map {:a 1 :b 2 :c 3 :d 4
                    :e 5
                    ::x 10000
                    :nested {:aa 1 'saa 10}}]
    (testing "error cases"
      (is (thrown? Exception (eval '(selector {:keys [a b]}))))
      (is (thrown? Exception (eval '(selector sample-map))))
      (is (thrown? Exception (eval '(selector nil))))
      (is (thrown? Exception (eval '(selector {})))))

    (testing "single directives return their values directly"
      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select keys-sel})]
        (is (= {:a 1 :b 2 :c 3 :d 4}
               (ex1 sample-map)))

        (testing "checked keys without :missing should throw"
          (is (thrown? Exception (ex1 (dissoc sample-map :d)))))

        (testing ":select with :or"
          (let [ex1 (selector {:keys [a b & :c :z]
                               :keys! [d]
                               :select keys-sel
                               :or {:z 42}})]
            (is (= {:a 1 :b 2 :c 3 :d 4 :z 42}
                   (ex1 sample-map))))))

      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :all keys-all})]
        (is (= sample-map (ex1 sample-map))))

      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :missing keys-missing})]
        (is (nil? (ex1 sample-map)))
        (is (= {:d nil} (ex1 (dissoc sample-map :d)))))

      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :excess keys-excess})]
        (is (= (dissoc sample-map :a :b :c :d) (ex1 sample-map)))))

    (testing ":select plus :missing"
      (testing "but nothing missing"
        (let [ex2 (selector {:keys [a b & :c :z]
                             :keys! [d]
                             :select keys-sel
                             :missing keys-missing})]
          (is (= {:select {:a 1 :b 2 :c 3 :d 4}}
                 (ex2 sample-map)))))

      (testing "nested with :missing regression"
        (let [f (selector {:req! {{:as c} :card}
                           :missing m})]
          (are [m exp] (= exp (f m))
            {}  {:card nil}
            nil {:card nil}
            {:card {}} nil
            {:card {:n 42}} nil))))

    (testing ":select plus :all"
      (let [ex3 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select keys-sel
                           :missing keys-missing
                           :all keys-all})]
        (is (= {:select {:a 1 :b 2 :c 3 :d 4}
                :all sample-map}
               (ex3 sample-map)))))

    (testing ":select, :all, and :excess"
      (let [ex4 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select keys-sel
                           :missing keys-missing
                           :all keys-all
                           :excess keys-excess})]
        (is (= {:select {:a 1 :b 2 :c 3 :d 4}
                :excess (dissoc sample-map :a :b :c :d)
                :all sample-map}
               (ex4 sample-map)))
        (testing "plus :missing"
          (is (= {:d nil}
                 (:missing (ex4 (dissoc sample-map :d))))))))

    (testing "directive names bound to _"
      (let [ex_ (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select _
                           :missing _
                           :all _
                           :excess _})]
        (is (= {:select {:a 1 :b 2 :c 3 :d 4}
                :excess (dissoc sample-map :a :b :c :d)
                :all sample-map}
               (ex_ sample-map)))))

    (testing "nested :select"
      (let [exnest (selector {{aa :aa saa 'saa
                               :select nest-sel} :nested
                              aqx ::x
                              :select tl-sel})]
        (is (= {::x 10000 :nested {:aa 1 'saa 10}}
               (exnest sample-map))))

      (testing "nested with :select regression"
        (let [f (selector {:req! {{:keys [a]} :card}
                           :missing m
                           :select  s})]
          (are [m exp] (= exp (f m))
            {}  {:missing {:card nil} :select {}}
            nil {:missing {:card nil}}
            {:card {}} {:select {:card {}}}
            {:card {:n 42}} {:select {:card {}}}
            {:card {:a 42}} {:select {:card {:a 42}}}))

        (let [f! (selector {:req! {{:keys! [a]} :card}
                            :missing m
                            :select  s})]
          (are [m exp] (= exp (f! m))
            {} {:missing {:card {:a nil}} :select {}}
            nil {:missing {:card {:a nil}}}
            {:card {}} {:missing {:card {:a nil}} :select {:card {}}}
            {:card {:n 42}} {:missing {:card {:a nil}} :select {:card {}}}
            {:card {:a 42}} {:select {:card {:a 42}}}))))

    (testing "nested selection behavior with _ bindings"
      (let [exnest_ (selector {{aa :aa saa 'saa
                                :select _} :nested
                               aqx ::x
                               :select _})]
        (is (= {::x 10000 :nested {:aa 1 'saa 10}}
               (exnest_ sample-map)))))

    (testing ":req! selector"
      (let [req!sel (selector {:keys! [a b],
                               :keys [d z & :c],
                               :req! {x ::x, {:keys [aa]} :nested},
                               :or {z 42},
                               :select sel
                               :excess exc})]
        (is (= {:select {:nested {:aa 1}, :z 42, ::x 10000, :c 3, :b 2, :d 4, :a 1},
                :excess {:e 5, :nested '{saa 10}}}
               (req!sel sample-map)))))))

