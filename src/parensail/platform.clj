(ns parensail.platform
  "What depends on the operating system. Each system has one namespace with the
  same functions. The rest of the application calls only this one."
  (:require [parensail.platform.linux :as linux]
            [parensail.platform.macos :as macos])
  (:import [java.lang ProcessHandle]))

(def ^:private system
  (if (= "Linux" (System/getProperty "os.name")) linux/functions macos/functions))

(defn confined
  "The command line that runs :argv under these limits. Paths are canonical.
  :root             the workspace, readable, and writable unless :read-only?
  :cwd              the directory to start in
  :scratch          a writable directory, or nil
  :write            more writable directories
  :replace          files that a program can create and replace as Git does, through
                    NAME.lock and NAME.new beside them
  :read             readable directories, with all that is in them, and files
  :executables      readable files, never directories
  :jdk              the Java installation, readable
  :protected        directories in a writable one that must not change
  :protect-git?     no Git configuration, hook or new .git can be written anywhere
  :pipe             a named pipe in a readable directory that can be written to, or nil
  :project-runtime? the public configuration that installed runtimes read at their start
  There is no network and no socket of another program. Installed programs are
  readable. Any other file is missing."
  [limits]
  ((:confined system) limits))

(defn program
  "The process that :argv of confined became, also when the system starts others
  around it. nil while it starts."
  ^ProcessHandle [^Process proc]
  ((:program system) proc))

(defn inner-id
  "The ID that a confined program sees for a process that it started."
  [^ProcessHandle child]
  ((:inner-id system) child))

(defn developer-tools
  "Git and other tools that are not in a directory for installed programs:
  :bin, a directory for the search path, and :readable paths."
  []
  ((:developer-tools system)))

(defn program-directories
  "Where installed programs are, in the order of a search path."
  []
  (:program-directories system))

(defn language-server-directories
  "Where a language server can be when the search path does not name it. The
  person's own installations come first."
  []
  (:language-server-directories system))

(defn locale
  "A UTF-8 locale that each installation has."
  []
  (:locale system))

(defn shared-parent?
  "Whether each entry of this directory is a tree of its own, such as a disk."
  [path]
  ((:shared-parent? system) (str path)))

(defn clipboard-image
  "A command that writes the image on the clipboard to a file as PNG, or no file:
  :argv, and :env with the names of the variables that it needs."
  [file]
  ((:clipboard-image system) (str file)))

(defn open-url
  "The command that shows a web address in the person's browser."
  [url]
  ((:open-url system) url))
