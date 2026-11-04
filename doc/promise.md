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

### promise ###
The class that implements promises.

Event Loops
-----------

### default-event-loop ###
Returns the default event loop.

### event-loop-run ###
Runs an event loop.

> [!IMPORTANT] If not started explictilty, the event loop returned by 
> `default-event-loop` is automatically ran at the end of the normal 
> execution if there exists a scheduled asynchronous operation, e.g., 
> a pending promise.

### event-loop-abort ###
Aborts an event loop.

Promises
--------

