(ns ac.kidlisp.orphans-test
  "Removing anonymous orphan pieces, against an in-memory Datomic.
   Run: clojure -M:test"
  (:require [clojure.test :refer [deftest is]]
            [datomic.api :as d]
            [ac.kidlisp.schema :as schema]
            [ac.kidlisp.handlers :as h]))

(defn- fresh-conn []
  (let [uri (str "datomic:mem://orphans-" (random-uuid))]
    (d/create-database uri)
    (let [conn (d/connect uri)]
      (schema/ensure! conn)
      @(d/transact conn
                   [{:db/id "base" :kidlisp/code "base" :kidlisp/hash "h0" :kidlisp/source "(wipe red)"}
                    {:kidlisp/code "twin" :kidlisp/hash "h1" :kidlisp/source "(wipe)"}
                    {:kidlisp/code "owned" :kidlisp/hash "h2" :kidlisp/source "(wipe)"
                     :kidlisp/author {:user/sub "auth0|me"}}
                    {:kidlisp/code "kept" :kidlisp/hash "h3" :kidlisp/source "(ink)"
                     :kidlisp/keeps [{:keep/token-id 7}]}
                    {:kidlisp/code "fork" :kidlisp/hash "h4" :kidlisp/source "(line)"
                     :kidlisp/forked-from "base"}])
      conn)))

(defn- erase [conn codes]
  ((h/erase-orphans conn) {:body-params {:codes codes}}))

(deftest only-unowned-pieces-nothing-depends-on-go
  (let [conn (fresh-conn)
        res  (erase conn ["twin" "owned" "kept" "fork" "base" "missing"])]
    (is (= 200 (:status res)))
    (is (= ["twin"] (get-in res [:body :erased])))
    (is (= {"owned" "has an author" "kept" "kept" "fork" "has a parent"
            "base" "has children" "missing" "not found"}
           (get-in res [:body :skipped])))
    (let [db (d/db conn)]
      (is (nil? (d/entid db [:kidlisp/code "twin"])) "the orphan is gone now")
      (is (nil? (d/entid db [:kidlisp/hash "h1"])) "and its hash is free")
      (is (some? (d/entid db [:kidlisp/code "owned"])) "the owned copy stays"))
    (is (= {"twin" "not found"} (get-in (erase conn ["twin"]) [:body :skipped])) "a retry is safe")))

(deftest codes-are-required
  (is (= 400 (:status (erase (fresh-conn) []))))
  (is (= 400 (:status (erase (fresh-conn) [7])))))
