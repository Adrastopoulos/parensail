------------------------------ MODULE Turn ------------------------------
(* One chat, seen as the things that can keep each other waiting. TLC looks at every
   order of events and checks that the chat always goes on, or shows the person what
   it asks. `bin/model` runs it.

   Nothing here promises that a model answers, a cell ends or the person replies. Only
   the limits of Parensail are sure to come (Fairness, at the end).

   Not covered: how long a limit is, what a message says, helpers, scripts without
   background work, two chats, and whether the code does what is written here. *)
EXTENDS Naturals

CONSTANTS Cells,       \* the cells that can exist at a time
          None,        \* no cell
          Limited,     \* FALSE takes the limits away, and TLC must then find a chat that hangs
          MaxCrashes   \* the launcher does not start a program again that always crashes

VARIABLES
  turn,      \* "idle", "model" (a request is open), "retry" (told, waits to ask again), "cell"
  front,     \* the cell that the turn waits for
  cell,      \* each cell: "none", "runs", "asks" (for the person), "ended" (the model has not heard)
  owner,     \* the cell whose question has the terminal
  inbox,     \* a message of another agent: "none" or "waits"
  stop,      \* the person has pressed the key that stops the turn
  room,      \* "free", or "full" when the next request must be shortened first
  notes,     \* "none", "written" (another request writes them) or "ready"
  up,        \* whether the core runs
  crashes

vars == <<turn, front, cell, owner, inbox, stop, room, notes, up, crashes>>

TypeOK ==
  /\ turn \in {"idle", "model", "retry", "cell"}
  /\ front \in Cells \cup {None}
  /\ cell \in [Cells -> {"none", "runs", "asks", "ended"}]
  /\ owner \in Cells \cup {None}
  /\ inbox \in {"none", "waits"}
  /\ room \in {"free", "full"}
  /\ notes \in {"none", "written", "ready"}
  /\ stop \in BOOLEAN /\ up \in BOOLEAN /\ crashes \in 0..MaxCrashes

Init ==
  /\ turn = "idle" /\ front = None /\ cell = [c \in Cells |-> "none"] /\ owner = None
  /\ inbox = "none" /\ stop = FALSE /\ room = "free" /\ notes = "none" /\ up = TRUE /\ crashes = 0

News == inbox = "waits" \/ \E c \in Cells : cell[c] = "ended"

(* Each new request of a turn tells the model what has ended and who has written. *)
Ask ==
  /\ turn' = "model" /\ front' = None /\ inbox' = "none"
  /\ cell' = [c \in Cells |-> IF cell[c] = "ended" THEN "none" ELSE cell[c]]

---------------------------------------------------------------------------
(* What can happen, or never happen *)

Prompt == up /\ turn = "idle" /\ Ask /\ UNCHANGED <<owner, stop, room, notes, up, crashes>>

Answer ==
  /\ up /\ turn = "model" /\ room = "free"
  /\ room' \in {"free", "full"}
  /\ \/ turn' = "idle" /\ stop' = FALSE /\ UNCHANGED <<front, cell>>
     \/ \E c \in Cells :
          /\ cell[c] = "none"
          /\ cell' = [cell EXCEPT ![c] = "runs"] /\ front' = c /\ turn' = "cell" /\ UNCHANGED stop
  /\ UNCHANGED <<owner, inbox, notes, up, crashes>>

CellEnds(c) ==
  /\ up /\ cell[c] = "runs" /\ cell' = [cell EXCEPT ![c] = "ended"]
  /\ UNCHANGED <<turn, front, owner, inbox, stop, room, notes, up, crashes>>

CellAsks(c) ==
  /\ up /\ cell[c] = "runs" /\ cell' = [cell EXCEPT ![c] = "asks"]
  /\ UNCHANGED <<turn, front, owner, inbox, stop, room, notes, up, crashes>>

Reply ==
  /\ up /\ owner # None
  /\ cell' = [cell EXCEPT ![owner] = "runs"] /\ owner' = None
  /\ UNCHANGED <<turn, front, inbox, stop, room, notes, up, crashes>>

Message ==
  /\ up /\ inbox = "none" /\ inbox' = "waits"
  /\ UNCHANGED <<turn, front, cell, owner, stop, room, notes, up, crashes>>

PressStop ==
  /\ up /\ turn # "idle" /\ stop' = TRUE
  /\ UNCHANGED <<turn, front, cell, owner, inbox, room, notes, up, crashes>>

Notes ==
  /\ up
  /\ \/ notes = "none" /\ turn = "model" /\ notes' = "written"
     \/ notes = "written" /\ notes' \in {"ready", "none"}
  /\ UNCHANGED <<turn, front, cell, owner, inbox, stop, room, up, crashes>>

(* The messages and the list of what ran are on disk. The rest goes. *)
Crash ==
  /\ up /\ crashes < MaxCrashes
  /\ up' = FALSE /\ crashes' = crashes + 1
  /\ turn' = "idle" /\ front' = None /\ owner' = None /\ stop' = FALSE /\ notes' = "none"
  /\ cell' = [c \in Cells |-> IF cell[c] = "none" THEN "none" ELSE "ended"]
  /\ UNCHANGED <<inbox, room>>

---------------------------------------------------------------------------
(* What Parensail does by itself *)

Wake == up /\ turn = "idle" /\ News /\ Ask /\ UNCHANGED <<owner, stop, room, notes, up, crashes>>

(* A shorter request never waits for the notes. *)
Shorten ==
  /\ up /\ turn = "model" /\ room = "full" /\ room' = "free"
  /\ notes' = IF notes = "ready" THEN "none" ELSE notes
  /\ UNCHANGED <<turn, front, cell, owner, inbox, stop, up, crashes>>

GiveUpRequest ==
  /\ Limited /\ up /\ turn = "model" /\ room = "free" /\ turn' = "retry"
  /\ UNCHANGED <<front, cell, owner, inbox, stop, room, notes, up, crashes>>

AskAgain ==
  /\ up /\ turn = "retry" /\ turn' = "model"
  /\ UNCHANGED <<front, cell, owner, inbox, stop, room, notes, up, crashes>>

TakeResult ==
  /\ up /\ turn = "cell" /\ cell[front] = "ended" /\ Ask
  /\ UNCHANGED <<owner, stop, room, notes, up, crashes>>

(* Also while the question of the cell is open. *)
LeaveCell ==
  /\ Limited /\ up /\ turn = "cell" /\ cell[front] # "ended" /\ Ask
  /\ UNCHANGED <<owner, stop, room, notes, up, crashes>>

Show ==
  /\ up /\ owner = None /\ \E c \in Cells : cell[c] = "asks" /\ owner' = c
  /\ UNCHANGED <<turn, front, cell, inbox, stop, room, notes, up, crashes>>

(* Ends the cell that the turn waits for, and nothing in the background. *)
EndTurn ==
  /\ up /\ stop /\ stop' = FALSE /\ turn' = "idle" /\ front' = None
  /\ cell' = [c \in Cells |-> IF c = front THEN "none" ELSE cell[c]]
  /\ owner' = IF owner = front THEN None ELSE owner
  /\ UNCHANGED <<inbox, room, notes, up, crashes>>

Restart ==
  /\ ~up /\ up' = TRUE
  /\ UNCHANGED <<turn, front, cell, owner, inbox, stop, room, notes, crashes>>

Next ==
  \/ Prompt \/ Answer \/ Reply \/ Message \/ PressStop \/ Notes \/ Crash
  \/ \E c \in Cells : CellEnds(c) \/ CellAsks(c)
  \/ Wake \/ Shorten \/ GiveUpRequest \/ AskAgain \/ TakeResult \/ LeaveCell \/ Show \/ EndTurn \/ Restart

Fairness ==
  /\ WF_vars(Wake) /\ WF_vars(Shorten) /\ WF_vars(GiveUpRequest) /\ WF_vars(AskAgain) /\ WF_vars(TakeResult)
  /\ WF_vars(LeaveCell) /\ WF_vars(Show) /\ WF_vars(EndTurn) /\ WF_vars(Restart)

Spec == Init /\ [][Next]_vars /\ Fairness

---------------------------------------------------------------------------
(* What must hold *)

OneOwner == owner # None => cell[owner] = "asks"
FrontIsThere == IF turn = "cell" THEN front # None /\ cell[front] # "none" ELSE front = None

RequestEnds   == turn = "model" ~> turn # "model"
RetryComes    == turn = "retry" ~> turn # "retry"
CellLetsGo    == turn = "cell" ~> turn # "cell"
StopWorks     == stop ~> ~stop
QuestionShown == (\E c \in Cells : cell[c] = "asks") ~> (owner # None \/ \A c \in Cells : cell[c] # "asks")
(* With a dead model service nobody can read the news. Then the person is told of each try. *)
NewsHeard     == News ~> (~News \/ turn = "retry")
ComesBack     == ~up ~> up
=========================================================================
