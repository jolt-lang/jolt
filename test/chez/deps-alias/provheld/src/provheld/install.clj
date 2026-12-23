(ns provheld.install
  "The declared provider of provheld.Clock. It registers nothing for the class,
  so the held registrations are all there is, and it is slow to load so that
  several threads miss the class while it loads.")

(when-let [started (resolve 'user/started)]
  (.await ^java.util.concurrent.CountDownLatch @started 10 java.util.concurrent.TimeUnit/SECONDS))
(Thread/sleep 200)
