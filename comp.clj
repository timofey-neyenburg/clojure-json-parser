(ns comp
  (:require [clojure.java.io :as io]))


(defn isc? [ci c]
  (= (char ci) c))


(defn isws? [ch]
  (some #{ch} (mapv int [\space \formfeed \backspace \tab \newline \return])))


(defn isn? [ch]
  (some #{ch} [\1 \2 \3 \4 \5 \6 \7 \8 \9 \0]))


(defn add-last-2 [vect el]
  (update vect (dec (count vect)) conj el))


(defn tokenize [fpath]
  (with-open [rdr (io/reader fpath)]
    (loop 
      [c (.read rdr) 
       tkns []
       ind 0
       build-lr false
       build-fn false
       fn -1
       lr ""]
      (if (>= c 0)
        (cond 
          (= build-lr true)
            (cond
              (isc? c \")
                (recur 
                  (.read rdr) 
                  (add-last-2 (add-last-2 tkns ind) (str lr \"))
                  (inc ind)
                  false build-fn fn (str lr \"))
              :else
                (recur 
                  (.read rdr) 
                  (add-last-2 tkns ind)
                  (inc ind)
                  build-lr build-fn fn (str lr (char c))))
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
          (isws? c)
            (recur 
              (.read rdr) 
              tkns
              (inc ind)
              build-lr build-fn fn lr)
          (isc? c \")
            (recur
              (.read rdr)
              (conj tkns [:LITERAL ind])
              (inc ind)
              true build-fn fn "\"")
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
