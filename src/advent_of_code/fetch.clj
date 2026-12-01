(ns advent-of-code.fetch
  "Fetches Advent of Code puzzle inputs into resources/.

  Usage: lein aoc <day>"
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str])
  (:import (java.net HttpURLConnection URL)))

(def ^:private year 2026)
(def ^:private max-day 25)

(def ^:private entities
  {"amp" "&" "lt" "<" "gt" ">" "quot" "\"" "apos" "'" "nbsp" " "})

(defn- base-url []
  (str/replace (or (System/getenv "AOC_BASE_URL") "https://adventofcode.com")
               #"/+\z" ""))

(defn- git-remote-url []
  (try
    (let [{:keys [exit out]} (shell/sh "git" "config" "--get" "remote.origin.url")
          url (str/trim out)]
      (when (and (zero? exit) (not (str/blank? url)))
        url))
    (catch Exception _ nil)))

(defn- user-agent []
  (or (some-> (System/getenv "AOC_USER_AGENT") str/trim not-empty)
      (str "lein-aoc (" (or (git-remote-url) "contact not configured") ")")))

(defn- session-cookie []
  (some-> (System/getenv "AOC_SESSION") str/trim not-empty))

(defn- decode-entities [text]
  (str/replace text #"&(#x[0-9A-Fa-f]+|#[0-9]+|[A-Za-z][A-Za-z0-9]*);"
               (fn [[match code]]
                 (cond
                   (str/starts-with? code "#x")
                   (try (String. (Character/toChars (Integer/parseInt (subs code 2) 16)))
                        (catch Exception _ match))
                   (str/starts-with? code "#")
                   (try (String. (Character/toChars (Integer/parseInt (subs code 1))))
                        (catch Exception _ match))
                   :else (get entities code match)))))

(defn- html->text [html]
  (-> html
      (str/replace #"(?s)<[^>]*>" "")
      decode-entities))

(defn- code->text [code]
  (let [text (-> code html->text (str/replace #"\r\n?" "\n"))]
    (when-not (str/blank? text)
      text)))

(defn- with-trailing-newline [text]
  (str (str/replace text #"\n+\z" "") "\n"))

(defn- first-article [html]
  (second (re-find #"(?s)<article[^>]*class=\"day-desc\"[^>]*>(.*?)</article>" html)))

(defn- first-code-block [text]
  (some-> (re-find #"(?s)<pre[^>]*>\s*<code[^>]*>(.*?)</code>\s*</pre>" text)
          second
          code->text))

(defn- extract-example
  "Extracts the first example input from the first part of a puzzle page."
  [html]
  (when-let [article (first-article html)]
    (let [lower (str/lower-case article)
          example-idx (str/index-of lower "for example")]
      (or (when example-idx
            (first-code-block (subs article example-idx)))
          (first-code-block article)
          (some-> (re-find #"(?s)<pre[^>]*>(.*?)</pre>" article)
                  second
                  code->text)
          (when example-idx
            (some-> (re-find #"(?s)<code[^>]*>(.*?)</code>" (subs article example-idx))
                    second
                    code->text))))))

(defn- http-get [url cookie]
  (try
    (let [connection ^HttpURLConnection (.openConnection (URL. url))]
      (try
        (.setRequestProperty connection "User-Agent" (user-agent))
        (when cookie
          (.setRequestProperty connection "Cookie" (str "session=" cookie)))
        (.setConnectTimeout connection 15000)
        (.setReadTimeout connection 60000)
        (.setInstanceFollowRedirects connection false)
        (let [status (.getResponseCode connection)
              stream (if (<= 200 status 299)
                       (.getInputStream connection)
                       (.getErrorStream connection))
              body (if stream
                     (with-open [reader (io/reader stream :encoding "UTF-8")]
                       (slurp reader))
                     "")]
          {:status status
           :body body
           :location (.getHeaderField connection "Location")})
        (finally
          (.disconnect connection))))
    (catch Exception e
      {:error e})))

(defn- warn [& msg]
  (binding [*out* *err*]
    (apply println msg)))

(defn- write! [file content]
  (io/make-parents file)
  (spit file content :encoding "UTF-8")
  (println "Wrote" (str file)))

(defn- puzzle-url [day]
  (str (base-url) "/" year "/day/" day))

(defn- input-url [day]
  (str (puzzle-url day) "/input"))

(defn- example-file [day]
  (io/file "resources" (format "day-%02d-example.txt" day)))

(defn- input-file [day]
  (io/file "resources" (format "day-%02d.txt" day)))

(defn- fetch-example! [day cookie]
  (let [{:keys [status body error]} (http-get (puzzle-url day) cookie)]
    (cond
      error
      (do (warn (str "Could not fetch the puzzle page: " (ex-message error))) false)

      (= 200 status)
      (if-let [example (extract-example body)]
        (do (write! (example-file day) (with-trailing-newline example)) true)
        (do (warn "Could not find an example input in the puzzle description.") false))

      (= 404 status)
      (do (warn (str "Day " day " is not available yet (HTTP 404).")) false)

      :else
      (do (warn (str "Could not fetch the puzzle page (HTTP " status ").")) false))))

(defn- login-error? [{:keys [status location]}]
  (or (#{400 401 403} status)
      (and (<= 300 status 399)
           (some-> location (str/includes? "login")))))

(defn- fetch-input! [day cookie]
  (let [{:keys [status error] :as response} (http-get (input-url day) cookie)]
    (cond
      error
      (do (warn (str "Could not fetch the puzzle input: " (ex-message error))) false)

      (= 200 status)
      (do (write! (input-file day) (:body response)) true)

      (login-error? response)
      (do (warn "AOC rejected the request. Check that AOC_SESSION contains a valid"
                "session cookie from a logged-in adventofcode.com browser session.")
          false)

      (= 404 status)
      (do (warn (str "Day " day " is not available yet (HTTP 404).")) false)

      :else
      (do (warn (str "Could not fetch the puzzle input (HTTP " status ").")) false))))

(defn- parse-day [arg]
  (when (re-matches #"\d{1,2}" (str arg))
    (let [day (Long/parseLong (str arg))]
      (when (<= 1 day max-day) day))))

(defn -main
  "Fetch the example and puzzle inputs for one Advent of Code 2026 day.

  Usage: lein aoc <day>  (day is 1-25)"
  [& args]
  (let [day (parse-day (first args))
        cookie (session-cookie)]
    (when-not day
      (warn "Usage: lein aoc <day> (day must be 1-25)")
      (System/exit 1))
    (when-not cookie
      (warn "AOC_SESSION is not set. Log in at https://adventofcode.com, copy the"
            "`session` cookie value, and set it in the AOC_SESSION environment variable.")
      (System/exit 1))
    (let [example-ok? (fetch-example! day cookie)
          input-ok? (fetch-input! day cookie)]
      (when-not (and example-ok? input-ok?)
        (System/exit 1)))))
