(* Dependency-surface extract for the tui oracle: lib/tui.ml
   observes only Notty_unix.winsize. The real implementation
   issues TIOCGWINSZ on the fd; here the driver scripts the
   result so terminal_size's winsize/env branching is
   differentially covered deterministically. *)
let scripted : (int * int) option ref = ref None
let winsize _fd = !scripted
