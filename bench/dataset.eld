;; Labeled benchmark dataset for comparing `writingwell-core' vs LLM proofreading.
;; Each item:
;;   (:id ID :category CAT :text TEXT :expect ((KIND SPAN) ...))
;; KIND is `word' or `syntax'; :expect nil means clean prose (negative control).
((:id "spell-01" :category spelling
  :text "The systm reduces latency significantly."
  :expect ((word "systm")))
 (:id "spell-02" :category spelling
  :text "We will recieve the final benchmark report tomorrow."
  :expect ((word "recieve")))
 (:id "spell-03" :category spelling
  :text "Their is a seperate module for parsing expressions."
  :expect ((word "seperate")))
 (:id "spell-04" :category spelling
  :text "This enviroment requires an independant verification step."
  :expect ((word "enviroment") (word "independant")))
 (:id "spell-05" :category gibberish
  :text "The parser encountered asdfghjkl during initialization."
  :expect ((word "asdfghjkl")))
 (:id "gram-01" :category grammar
  :text "He go to the laboratory every morning."
  :expect ((syntax "go")))
 (:id "gram-02" :category grammar
  :text "She ate a apple before the meeting started."
  :expect ((syntax "a")))
 (:id "gram-03" :category grammar
  :text "The the compiler rejected the malformed expression."
  :expect ((syntax "The the")))
 (:id "gram-04" :category grammar
  :text "They was waiting for the build to complete."
  :expect ((syntax "was")))
 (:id "gram-05" :category grammar
  :text "Each of the modules have its own test suite."
  :expect ((syntax "have")))
 (:id "mixed-01" :category mixed
  :text "He go fast to recieve a apple."
  :expect ((syntax "go") (word "recieve") (syntax "a")))
 (:id "mixed-02" :category mixed
  :text "The algorithim dont scale well under heavy load."
  :expect ((word "algorithim") (syntax "dont")))
 (:id "clean-01" :category clean
  :text "Caching reduces tail latency without sacrificing correctness."
  :expect nil)
 (:id "clean-02" :category clean
  :text "Every layer compiles cleanly in batch Emacs with warnings treated as errors."
  :expect nil)
 (:id "clean-03" :category clean
  :text "The parser converts deterministic S-expressions into typed structures."
  :expect nil)
 (:id "clean-04" :category clean
  :text "We measured median and ninety-fifth percentile latency across twenty sentences."
  :expect nil)
 (:id "clean-05" :category clean
  :text "Pure transformations remain isolated from buffer and process side effects."
  :expect nil)
 (:id "clean-06" :category clean
  :text "The archive checksum is verified before the native library is loaded."
  :expect nil))
