(ns comp
  (:require [clojure.java.io :as io]))


(defn isc? [ci c]
  (= (char ci) c))


(defn isws? [ch]
  (some #{ch} (mapv int [\space \formfeed \backspace \tab \newline \return])))


(defn isn? [ch]
  (some #{ch} (mapv int [\1 \2 \3 \4 \5 \6 \7 \8 \9 \0])))


(defn upd-last-2 [vect el]
  (let [outer-ind (dec (count vect))]
    (let [inner-ind (dec (count (get vect outer-ind)))]
      (assoc-in vect [outer-ind inner-ind] el))))


(defn add-last-2 [vect el]
  (update vect (dec (count vect)) conj el))


(defn parse [tokens]
  (loop 
    [t 0 obj {} cur-key nil]
    (cond
      (= (first (get tokens t)) :LEFT_BRACK)
        (recur 
          (inc t) obj cur-key))))


(defn tokenize [fpath]
  (with-open [rdr (io/reader fpath)]
    (loop 
      [c (.read rdr) 
       tkns []
       ind 0
       build-lr false
       build-fn false
       fn ""
       lr ""]
      (if (>= c 0)
        (cond 
          (= build-lr true)
            (cond
              (isc? c \")
                (recur 
                  (.read rdr) 
                  (add-last-2 (upd-last-2 tkns ind) (str lr \"))
                  (inc ind)
                  false build-fn fn "")
              :else
                (recur 
                  (.read rdr) 
                  (upd-last-2 tkns ind)
                  (inc ind)
                  build-lr build-fn fn (str lr (char c))))
          (= build-fn true)
            (cond 
              (isn? c)
                (recur 
                  (.read rdr) 
                  (upd-last-2 tkns ind)
                  (inc ind)
                  build-lr build-fn (str fn (char c)) lr)
              (isc? c \.)
                (cond 
                  (.contains fn (char c))
                    (recur 
                      c
                      (add-last-2 tkns fn)
                      ind
                      build-lr false "" lr)
                  :else
                    (recur 
                      (.read rdr) 
                      (upd-last-2 tkns ind)
                      (inc ind)
                      build-lr build-fn (str fn (char c)) lr))
              :else
                (recur 
                  c
                  (add-last-2 tkns fn)
                  ind
                  build-lr false "" lr))
          (isc? c \{)
            (recur 
              (.read rdr) 
              (conj tkns [:LEFT_BRACK ind ind])
              (inc ind)
              build-lr build-fn fn lr)
          (isc? c \})
            (recur 
              (.read rdr) 
              (conj tkns [:RIGHT_BRACK ind ind])
              (inc ind)
              build-lr build-fn fn lr)
          (isc? c \[)
            (recur 
              (.read rdr) 
              (conj tkns [:LEFT_SBRACK ind ind])
              (inc ind)
              build-lr build-fn fn lr)
          (isc? c \])
            (recur 
              (.read rdr) 
              (conj tkns [:RIGHT_SBRACK ind ind])
              (inc ind)
              build-lr build-fn fn lr)
          (isc? c \,)
            (recur 
              (.read rdr) 
              (conj tkns [:COMMA ind ind])
              (inc ind)
              build-lr build-fn fn lr)
          (isc? c \:)
            (recur 
              (.read rdr) 
              (conj tkns [:SEMIC ind ind])
              (inc ind)
              build-lr build-fn fn lr)
          (isc? c \.)
            (recur 
              (.read rdr) 
              (conj tkns [:DOT ind ind])
              (inc ind)
              build-lr build-fn fn lr)
          (isws? c)
            (recur 
              (.read rdr) 
              tkns
              (inc ind)
              build-lr build-fn fn lr)
          (isc? c \")
            (recur
              (.read rdr)
              (conj tkns [:LITERAL ind ind])
              (inc ind)
              true build-fn fn "\"")
          (isc? c \-)
            (recur
              (.read rdr)
              (conj tkns [:NUMBER ind ind])
              (inc ind)
              build-lr true "-" lr)
          (isn? c)
            (recur
              (.read rdr)
              (conj tkns [:NUMBER ind ind])
              (inc ind)
              build-lr true (char c) lr)
          :else
            (recur 
              (.read rdr) 
              (conj tkns [:INV ind ind])
              (inc ind)
              build-lr build-fn fn lr))
        tkns))))


(defn main [] 
  (let [t (tokenize "/home/timaracov/main_files/dev/notwork/petprjcts/clojure___/jsonc/example.json")]
    (doseq [tl t]
      (println tl))))


(main)
