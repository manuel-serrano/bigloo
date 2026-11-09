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
,(implementation-path "../api/http/src/Llib/scheduler_pool.scm")
,(implementation-path "../api/http/src/Llib/types.scm")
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


### http-pool-scheduler ###

### %http-message ###

### http-request ###

### %http-response ###

### http-response-string ###

### http-response-file ###

### &io-parse-method-error ###
