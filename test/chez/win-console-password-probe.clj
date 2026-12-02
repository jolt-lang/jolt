;; Console.readPassword on a real Windows console (#1979). Run by tests.yml's
;; windows-deps job in a fresh console (Start-Process, no -NoNewWindow), since
;; the runner's own std handles are pipes and System/console is nil there.
;;
;; Keystrokes go into this process's own console input buffer through
;; WriteConsoleInputW, ahead of each read. The console echoes typed-ahead input
;; as the read consumes it, under the mode in force for THAT read, so what ends
;; up on the screen (ReadConsoleOutputCharacterW) shows whether echo was off.
;; readLine runs first as the control: its line must be on the screen, which
;; shows the injection and the screen read both work.
;;
;; Writes a map to the file JOLT_CONSOLE_OUT names; the step compares it whole.
(require '[clojure.string :as str]
         '[jolt.ffi :as ffi])

(ffi/load-library "kernel32.dll")
(ffi/defcfn get-std-handle "GetStdHandle" [:uint32] :pointer)
(ffi/defcfn get-console-mode "GetConsoleMode" [:pointer :pointer] :int)
(ffi/defcfn write-console-input "WriteConsoleInputW" [:pointer :pointer :uint32 :pointer] :int)
;; the COORD argument is two SHORTs passed by value: {0,0} as one 32-bit word
(ffi/defcfn read-output-chars "ReadConsoleOutputCharacterW"
  [:pointer :pointer :uint32 :uint32 :pointer] :int)

(def stdin (get-std-handle 0xFFFFFFF6))   ; STD_INPUT_HANDLE, (DWORD)-10
(def stdout (get-std-handle 0xFFFFFFF5))  ; STD_OUTPUT_HANDLE, (DWORD)-11

(defn echo-on? []
  (let [mode (ffi/alloc :uint32)]
    (when (zero? (get-console-mode stdin mode))
      (throw (ex-info "GetConsoleMode failed on stdin" {})))
    (not (zero? (bit-and (ffi/read mode :uint32) 4)))))  ; ENABLE_ECHO_INPUT

;; One INPUT_RECORD is 20 bytes: EventType (WORD) at 0, then the
;; KEY_EVENT_RECORD at 4: bKeyDown (BOOL) 4, wRepeatCount 8,
;; wVirtualKeyCode 10, wVirtualScanCode 12, uChar (WCHAR) 14,
;; dwControlKeyState 16. Each key is a press and a release; Enter ends the line.
(defn type! [s]
  (let [events (for [c (concat (map int s) [13]) down [1 0]] [c down])
        n (count events)
        buf (ffi/alloc (* 20 n))
        written (ffi/alloc :uint32)]
    (doseq [[i [c down]] (map-indexed vector events)]
      (let [off (* 20 i)]
        (ffi/write buf :uint16 1 off)                  ; KEY_EVENT
        (ffi/write buf :int32 down (+ off 4))
        (ffi/write buf :uint16 1 (+ off 8))
        (ffi/write buf :uint16 (int (Character/toUpperCase (char c))) (+ off 10))
        (ffi/write buf :uint16 c (+ off 14))))
    (when (zero? (write-console-input stdin buf n written))
      (throw (ex-info "WriteConsoleInputW failed" {})))))

;; The first 4000 cells of the screen buffer from the top-left, rows run
;; together: the fresh console holds only what this probe put there.
(defn screen []
  (let [n 4000
        buf (ffi/alloc (* 2 n))
        got (ffi/alloc :uint32)]
    (when (zero? (read-output-chars stdout buf n 0 got))
      (throw (ex-info "ReadConsoleOutputCharacterW failed" {})))
    (apply str (for [i (range (ffi/read got :uint32))]
                 (char (ffi/read buf :uint16 (* 2 i)))))))

(def result
  (try
    (let [c (System/console)
          echo-before (echo-on?)
          _ (type! "shownline1")
          line (.readLine c)
          _ (type! "hidden42pw")
          pw (.readPassword c)
          echo-after (echo-on?)
          scr (screen)]
      {:line line
       :pw (when pw (String. pw))
       :echo-before echo-before
       :echo-after echo-after
       :line-echoed (str/includes? scr "shownline1")
       :pw-echoed (str/includes? scr "hidden42pw")})
    (catch Throwable e {:error (str e)})))

(spit (System/getenv "JOLT_CONSOLE_OUT") (pr-str result))
