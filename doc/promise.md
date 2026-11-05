<!--==================================================================-->
<!--    serrano/prgm/project/bigloo/5.0a/doc/promise.md               -->
<!--    ----------------------------------------------------------    -->
<!--    Author      :  manuel serrano                                 -->
<!--    Creation    :  Mon Apr 13 10:38:02 2026                       -->
<!--    Last change :                                                 -->
<!--    Copyright   :  2026 manuel serrano                            -->
<!--    -----------------------------------------------------------   -->
<!--    Promises                                                      -->
<!--==================================================================-->

,(implementation-path "../runtime/Llib/promise.scm")
,(example-path "../test/src/promise.bgl")

Promises and Event Loops
========================

Bigloo supports promises and event loops which enable asynchronous
programming (see chapter [Async](./async.html)). It enables fine
control over the event loop that can handle promises and various
asynchronous events, such as http events (see chapter [HTTP](./http.html)).

Classes
-------

### event-loop ###
The class that implements event loops.

  * `onready`, if provided, must be a procedure of one argument. It is invoked
  once when the event loop starts running passing itself as argument.
  * `keep-alive`, if `#f` the loop ends when its action queue is empty.
  When it is `#t`, the loop ends only after `event-loop-abort` is called.

### promise ###
The class that implements promises.

Event Loops
-----------

### default-event-loop ###
Returns the default event loop.

### event-loop-run ###
<!-- [:@C-jvm] -->
Runs an event loop.

> [!IMPORTANT] If not started explictilty, the event loop returned by 
> `default-event-loop` is automatically ran at the end of the normal 
> execution if there exists a scheduled asynchronous operation, e.g., 
> a pending promise.

### event-loop-abort ###
<!-- [:@C-jvm] -->
Aborts an event loop.

### event-loop-exec ###
<!-- [:@C-jvm] -->
Push an action to be executed in the event loop. The action is a procedure
of one argument, which will be eventually invoked with the last argument
passed to `event-loop-exec`.

> [!NOTE] The action will be executed by the thread running the event loop,
> which might be different from that calling `event-loop-exec`.

### event-loop-call ###
<!-- [:@C-jvm] -->
As `event-loop-exec` but returns the value produced by the action to the
caller.

Promises
--------

### make-promise ###
Builds a promise object and runs the executor by passing it two functions:
a resolve and a reject. If the promise resolves, the `then` procedures
attached to it executes. If the promise rejects, the attached 
`catch` procedures executes.

By default promises are to be executed by the `default-event-loop` unless
an alternative loop is passed via the `event-loop:` keyword argument.

### then ###
Invokes `proc` with the value passed to `o`'s resolver. Returns a new promise.

### catch ###
Invokes `proc` with the value passed to `o`'s rejecter. Returns a new promise.
