# biff.fx

An approach for separating your application logic from side effects via state machines. Each state
is a pure function, and effects happen on the edges (during state transitions). Also contains some
convenience functions for defining Reitit routes with state machine handlers.
