;; read beside data_readers.clj, and may have reader conditionals
{my/cljc drtest.reader/cljc-reader
 my/plat #?(:clj drtest.reader/clj-reader :default drtest.reader/cljc-reader)}
