;; A file that loads on first use, under lazy-shims-mu: runtime.ss writes both tables too.
(hashtable-set! bad-lazy "from the file" #t)
(hashtable-set! ok-lazy "from the file" #t)
