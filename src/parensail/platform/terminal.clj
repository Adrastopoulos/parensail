(ns parensail.platform.terminal
  "Takes the terminal of the person away from every program that this process will
  start. A program that asks something in the terminal, such as a password, would wait
  for keys that go to the interface, and write over it. Without a controlling terminal
  the system refuses to open /dev/tty, and the program ends with an error instead.
  This holds for every way to start a program, also in a hook or a library, because a
  new process gets this from the one that starts it. The own standard input and output
  of this process stay open."
  (:require [parensail.platform.program :as program])
  (:import [java.lang ProcessBuilder$Redirect ProcessHandle]
           [java.lang.foreign AddressLayout Arena FunctionDescriptor Linker Linker$Option MemoryLayout ValueLayout ValueLayout$OfInt
            ValueLayout$OfLong]
           [java.lang.invoke MethodHandle]
           [java.util.concurrent TimeUnit]))

(def ^:private ^ValueLayout$OfInt number ValueLayout/JAVA_INT)
(def ^:private ^ValueLayout$OfLong long-number ValueLayout/JAVA_LONG)
(def ^:private ^AddressLayout address ValueLayout/ADDRESS)

(defn- function
  "A function of the C library that returns an int. fixed counts the arguments
  before the variable ones, which some processors pass in another way."
  [name arguments fixed]
  (let [linker (Linker/nativeLinker)
        handle (.downcallHandle linker (.orElseThrow (.find (.defaultLookup linker) name))
                                (FunctionDescriptor/of number (into-array MemoryLayout arguments))
                                (into-array Linker$Option (when fixed [(Linker$Option/firstVariadicArg (int fixed))])))]
    (fn [& values] (.invokeWithArguments ^MethodHandle handle ^objects (object-array values)))))

(def ^:private forward
  "Passes the signals of the terminal on to the process that started this, until that
  one ends. Its input is a pipe from there, which then closes."
  "exec 3<&0
for signal in HUP INT QUIT WINCH; do trap \"kill -$signal $PPID\" $signal; done
cat <&3 > /dev/null &
echo ready
exec > /dev/null
while kill -0 $! 2> /dev/null; do wait $!; done")

(defn- keep-signals!
  "Starts the one program that keeps the terminal. It never reads from it."
  []
  (let [^Process proc (program/converse! (doto (ProcessBuilder. ^java.util.List ["/bin/sh" "-c" forward])
                                           (.redirectError ProcessBuilder$Redirect/DISCARD)))
        ready (future (.read (.getInputStream proc)))]
    ;; Before it is ready, a signal would end it.
    (when-not (pos? (long (deref ready 5000 -1)))
      (.destroyForcibly proc)
      (.waitFor proc 1 TimeUnit/SECONDS)
      (throw (ex-info "Cannot prepare the terminal: /bin/sh did not answer within 5 seconds." {})))
    ;; Java waits for the end of a program in a system call, and the JVM lets such a
    ;; thread delay its own end by 300 ms. So the program ends first.
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. ^Runnable (fn []
                                           (.close (.getOutputStream proc))
                                           (.waitFor proc 200 TimeUnit/MILLISECONDS))
                               "parensail-terminal"))))

(defn leave!
  "Gives up the controlling terminal, if there is one. request is the number of
  TIOCNOTTY. With signals-stop? the system then sends this process no signals of the
  terminal any more, so another one passes them on. Returns whether /dev/tty is out of
  reach. It is not for the first process of a session, which cannot leave it alone."
  [{:keys [request signals-stop?]}]
  (let [open (function "open" [address number number] 2)
        close (function "close" [number] nil)
        ioctl (function "ioctl" [number long-number number] 2)
        session (function "getsid" [number] nil)
        read-and-write (int 2)]
    (with-open [arena (Arena/ofConfined)]
      (let [path (.allocateFrom arena "/dev/tty")
            open! #(open path read-and-write (int 0))
            terminal (open!)]
        (or (neg? (long terminal))
            (try
              (when-not (= (long (session (int 0))) (.pid (ProcessHandle/current)))
                (when signals-stop? (keep-signals!))
                (zero? (long (ioctl terminal (long request) (int 0)))))
              (finally (close terminal))))))))
