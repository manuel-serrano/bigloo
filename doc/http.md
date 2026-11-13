<!--==================================================================-->
<!--    serrano/prgm/project/bigloo/5.0a/doc/http.md                  -->
<!--    ----------------------------------------------------------    -->
<!--    Author      :  manuel serrano                                 -->
<!--    Creation    :  Mon Apr 13 10:38:02 2026                       -->
<!--    Last change :                                                 -->
<!--    Copyright   :  2026 manuel serrano                            -->
<!--    -----------------------------------------------------------   -->
<!--    HTTP                                                          -->
<!--==================================================================-->

,(implementation-path "../runtime/Unsafe/http.scm")
,(implementation-path "../api/http/src/Llib/scheduler.scm")
,(implementation-path "../api/http/src/Llib/scheduler_pool.scm")
,(implementation-path "../api/http/src/Llib/types.scm")
,(implementation-path "../api/http/src/Llib/accept.scm")
,(example-path "../test/src/http0.bgl")

HTTP
====

This chapter documents the apis for HTTP client and HTTP server programming
with Bigloo.

HTTP Client
-----------

### http-client ###

Established an HTTP connection over an opened socket and returns that socket.

It is an error to specify a header twice. In particular, it is illegal
to re-define keyword-ed arguments in the `header:` list. For
instance, it is illegal to include in the `header:` actual list
value a value for the 'Connection' HTTP connection.

The optional argument `args` is used for `post` method. The actual
value should be a list of lists. Each of these sublists must have two
values:

  * the argument name
  * the argument actual value

The argument name can be either a string which is the name of the
argument or a list of two elements. In that case, the first element of
these list is the argument name. The second element should be a string
that denotes additional parameter.

```bigloo
(let ((s (make-client-socket "localhost" 8080)))
   (http-client s "/"
      :method 'post
      :header '((enctype: "multipart/form-data"))
      :args `(("x" "foo") (("foo.scm" "filename=\"foo.scm\"\nContent-type: application/octet-stream" ,(with-input-from-file "foo.scm" read-string)))))
   ...)
```

An http connection blocks until the connection is established. If the
optional argument `timeout` is provided, the connection must be
established before the specified time interval elapses. The timeout
is expressed in microseconds.

Example:

```bigloo
,(include "./examples/c/wget.bgl")
```

<span></span>


### &http-error ###

### &http-redirection ###

### &http-redirection-error ###

### &http-status-error ###

### http-read-line ###
Reads one crlf termined line from the input port `p`. The returned string
contains the line termination. Returns the eof object at the end of file.

### http-read-crlf ###
Reads CRLF terminated line containing only space and tab characters.
Returns the string `"\r\n"`. Raises an `&io-parse-error` is the line
contains other characters.

### http-parse-status-line ###
Parses an HTTP/1.1 (section 6.1) status line of the the form:

```bnf
<StatusLine> --> <HTTPVersion> <Integer> <String> CRFL

<HTTPVersion> --> http / <digit>.<digit>
  | HTTP / <digit>.<digit>
  | https / <digit>.<digit>
  | HTTPS / <digit>.<digit>
  | ICY
```

On success, it returns the values:

  * the http protocol;
  * the status code;
  * the reason string (including the CRLF termination) if the line
  
On failure, raises an `&io-parse-error`.

### http-parse-header ###
Parses an HTTP request header from the input-port `ip`. If provided,
the optional argument `op` must be an output port. It is used to honor
HTTP requests that _expect_ an immediate acknowledge (e.g., a `expect:
100-continue`  header field).

On success `http-parse-header` returns:

  * The list of properties found in the header;
  * the hostname;
  * the port;
  * the content length;
  * the transfer encoding property;
  * the authorization information;
  * the proxy authorization information;
  * the connection.
  
On failure, it raises an `&io-parse-error`.

### http-parse-response ###
Parses the whole response of an HTTP request. The argument `procedure`
is invoked with five arguments:

  * the input port to read the characters of the response,
  * the status code,
  * the header of the response,
  * the content length,
  * the type encoding.

### http-response-body->port ###
Parses an HTTP response and builds an output port that delivers the 
characters of the content.

### http-chunks->procedure ###
Returns a procedure that each time invoked returns the next chunk of
a _chunked_ http response, i.e., an http response that announces a _chunked_
transfer encoding.

### http-chunks->port ###
Returns an input port the delivers the body of a _chuncked_ http response.

### http-send-chunks ###
Reads an http chunked response and output the read chunks to the output port.
If `trailer` is true, sends all the character after the last chunk.

Closing `ip` closes automatically the returned chunked port.



HTTP Server
-----------

The HTTP server API is implemented in the HTTP library supports. Many
HTTP features require multi-threading and ssl support. 

> [!IMPORTANT] A module implementing a full-fledged HTTP server must
> uses the http, pthread, and ssl libraries. They must all be imported
> in the mail module. Example:

```bigloo
(module http-ex
  (library http)
  (library ssl)
  (library pthread))
```

### http-scheduler ###
This is the super class of HTTP schedulers that are implementations of
HTTP server. 

To start an HTTP server, see ```http-server-run``` below.

### http-pool-scheduler ###
This is currently the only available implementation of an `http-scheduler`.
The fields are:

  * `onrequest`: a function that is invoked on each new request. It is
  passed a `http-request` object.
  * `onready`: an optional function that is invoked when the server is
  ready to receive HTTP requests. When provided, `onready`
  is passed the scheduler itself.
  * `onend`: an optional function that is invoked when the server
  shuts down. When provided, `onend` is passed the scheduler itself.
  * `onerror`: on optional function is that invoked when an error
  occurs. When provided, it is passed the current error.
  * `accept-timeout`: a timeout, in milli-second, to complete the reception
  of a new message.
  * `keep-alive-timeout`: a timeout, in milli-second, to keep alive HTTP/1.1
  requests that ask it.

### %http-message ###
This is the super class of all http request. Its fields are:

  * `seconds`: a time stamp in seconds for that message.
  * `socket`: the internal socket from which the message has been created.
  * `header`: the HTTP header of the message, whether it is an input or
  out message.
  * `content-length`: the number of character of the payload of the message
  of `-1` if that length is unknown.
  * `charset`: the character encoding of the message.

### http-request ###
The class of HTTP requests, i.e., incoming messsages. Its fields are:

  * `id`: an identifier.
  * `transfer-encoding`: the encoding of the request.
  * `http`: the name of the HTTP protocol used for that request.
  * `host`: the host name of the request.
  * `port`: the port number of the request.
  * `userinfo`: an optional user information associated with the request.
  * `scheme`: the scheme of the requested url.
  * `method`: the HTTP request, e.g., `GET`, `POST`.
  * `path`: the path of the request.
  * `abspath`: the absolute path of the request.
  * `query`:
  * `connection`: the nature of the connection, e.g. `keep-alive`.
  * `authorization`: an optional request authorization found in the 
  header.
  * `connection-timeout`: the timeout of `keep-alive` requests.
  

### %http-response ###
The class of HTTP responses, i.e. outgoing messages.

  * `content-type`: the mime type of the response.
  * `bodyp`: a boolean that indicates whether there is a payload for that
  message or not.
  * `server`: the server name
  * `timeout`: a timeout for delivering the response.

### http-response-string ###
This class is to be used to return a Bigloo string as response.

  * `body`: the character of the response.

### http-response-file ###
This class is to be used to return the whole content of a file to a client.

  * `file`: the file to be returned.
  * `size`: how many characters of that file to be transfered.
  * `offset`: a character offset in the file.
  
Although, file delivery can be implemented with `http-response-string` with
a code such as:

```bigloo
(instantiate::http-response-string
   (body (call-with-input-file path read-string)))
```

This is not a recommended practice as the implementation of the
`http-response-file` is generally significantly more efficient. On the
host platform that supports it, `http-response-file` uses the system
feature that enables transfering a file without explictly reading its
characters in user lang.

### &io-parse-method-error ###

This class is used to notify HTTP message parsing errors.

### http-server-run ###

The function `http-server-run` spawns an http scheduler, i.e., an http
server, accepting connections on the socket it is passed. The optional
arguments are:

  * `wait`: a bool that tells if the execution should stop until the
  server is aborted.
  * `event-loop`: an optional event loop in which running the scheduler.
  * `blacklist`: a list black listed host names represented as strings.
  
An http server can be either executed as a regular expression or
inside an event loop. If the server is executed as a regular
expression, it is up to the program to run the server in a thread if
needed. If the server is executed inside an event loop (see [Promises and Event Loops](./async.html), it will run as
long as the event loop runs.

### http-server-abort ###
