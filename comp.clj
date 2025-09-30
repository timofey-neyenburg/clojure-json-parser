(ns comp
  (:require [clojure.java.io :as io]))

;;utils

(defn isc? [ci c]
  (= (char ci) c))

(defn isws? [ch]
  (some #{ch} (mapv int [\space \formfeed \backspace \tab \newline \return])))

(defn isn? [ch]
  (some #{ch} (mapv int [\1 \2 \3 \4 \5 \6 \7 \8 \9 \0])))

(defn upd-last-2 [vect el]
  (let [outer-ind (dec (count vect))]
    (assoc-in 
      vect 
      [outer-ind 
       (dec 
         (count 
           (get vect outer-ind)))] 
      el)))

(defn add-last-2 [vect el]
  (update vect (dec (count vect)) conj el))

(defn ist? [tkns ind tok]
  (= (first (get tkns ind)) tok))

(defn ists? [tkns ind toks]
  (some #{(first (get tkns ind))} toks))

;; parser

(defn parse [tokens]
  (loop 
    [t 0 
     queue []]
    (println t queue)
    (read-line)
    (cond
      (ist? tokens t :LEFT_BRACK)
        (cond 
          (empty? queue)
            (recur 
              (inc t) 
              (assoc queue 0 {}))
          :else
            (throw (Exception. "Invalid character")))
      (ist? tokens t :RIGHT_BRACK)
        (recur 
          (inc t) 
          queue)
      (ist? tokens t :LITERAL)
        (recur 
          (inc t) 
          (assoc queue 0 (last (get tokens t))))
      (ist? tokens t :SEMIC)
        (recur 
          (inc t) 
          queue)
      (ist? tokens t :COMMA)
        (recur 
          (inc t) 
          queue)
      :else
        {})))

(defn lexer [tokens]
  (loop [t 0 et []]
    (println t et)
    (read-line)
    (cond
      (not (= et []))
        (cond 
          (not (ists? tokens t et))
            (throw 
              (Exception. 
                (str "Expected: " et))))
      (ist? tokens t :LEFT_BRACK)
        (recur 
          (inc t) 
          [:LITERAL])
      (ist? tokens t :RIGHT_BRACK)
        (recur 
          (inc t) 
          [:SEMIC :LEFT_BRACK])
)))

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


(def t (tokenize "/home/timaracov/main_files/dev/notwork/petprjcts/clojure___/jsonc/example.json"))
(println t)
(def p (parse t))
(println p)
