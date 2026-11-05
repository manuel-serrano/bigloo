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
The class that implements event loops. An event loop maintain an
internal queue (the `queue` and `endqueue` properties) of actions to
be executed and counter (the `count` property) that incremented and
decremented when an action is pushed or removed from the queue. The
loop executes while its counter is strictly positive.

  * `onready`, if provided, must be a procedure of one argument. It is invoked
  once when the event loop starts running passing itself as argument.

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

### event-loop-inc! ###
Increments the internal event loop counter.

### event-loop-dec! ###
Decrements the internal event loop counter.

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

### event-loop-exec/dec! ###
<!-- [:@C-jvm] -->
As `event-loop-exec` but also decrements the loop counter.

### event-loop-call ###
<!-- [:@C-jvm] -->
As `event-loop-exec` but returns the value produced by the action to the
caller.

Promises
--------

### make-promise ###
Builds a promise object and runs the executor by passing it two
functions: a resolver and a rejecter. If the resolver is invoked,
the promise _resolves_ or _fullfills_. If the rejecter is invoked, the
promise _rejects_., the `then` procedures attached to it executes. If the
promise rejects, the attached `catch` procedures executes.

By default promises are to be executed by the `default-event-loop` unless
an alternative loop is passed via the `event-loop:` keyword argument.

> [!NOTE] Combined with asynchronous functions (see [async](./async.html))
> promise is an alternative to multi-threading to implement non
> blocking operations.

### then ###
Attaches the `proc` handler to the promise `o`, which is invoked if `o`
fullfills and it receives the argument passed to `o`'s resolver function.
It returns a new promise.

### then* ###
Chains `then` procedures.

### catch ###
Attaches the `proc` handler to the promise `o`, which is invoked if `o`
rejects and it receives the argument passed to `o`'s rejected function.
It returns a new promise.

### make-promise-resolved ###
Creates a resolved promise with `val`. If `val` is itself a promise, it is
merely returned.

### make-promise-rejected ###
Creates a rejected promise with `val`.

### make-promise-all ###
Returns a promise that fullfills when all the promises passes as arguments
in the vector fullfill. It fullfills with a vector of all fullfilled values.
The created promise rejects if any of the promises rejects. It rejects
with the first rejected value.

### make-promise-any ###
Returnsa a promise that fullfills if any of the promises it receives fullfills.
It rejects if all its arguments rejects with a vector of rejection values.

### make-promise-race ###
Returnsa a promise that settles with the first promise that settles.
