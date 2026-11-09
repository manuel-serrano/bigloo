<!--==================================================================-->
<!--    serrano/prgm/project/bigloo/5.0a/doc/internet.md              -->
<!--    ----------------------------------------------------------    -->
<!--    Author      :  manuel serrano                                 -->
<!--    Creation    :  Mon Apr 13 10:38:02 2026                       -->
<!--    Last change :                                                 -->
<!--    Copyright   :  2026 manuel serrano                            -->
<!--    -----------------------------------------------------------   -->
<!--    Internet                                                      -->
<!--==================================================================-->

,(implementation-path "../runtime/Unsafe/url.scm")
,(implementation-path "../runtime/Unsafe/http.scm")
,(example-path "../test/src/internet.bgl")

Internet
========

URL
---

### url? ###
Returns `#t` iff `str` is a valid URL.

### url-parse ###
The argument `url` can either be a string or an input-port. The function
`url-parse` parses the url and returns four values:

  * the protocol,
  * the optional user info,
  * the host name,
  * the port number,
  * the absolute path

<span></span>

### url-sans-protocol-parse ###

The argument `url` can either be a string or an input-port.

This function behaves as `url-parse` except that it assumes that the protocol
part of the url has already been extracted from the URI. It is explicitly
provided using the `protocol` argument.

### http-url-parse ###
The argument `url` can either be a string or an input-port. As 
`url-parse`, it returns four values.

This function parses URLs as found in HTTP GET responses.

### url-path-encode ###
Encodes a path that can be used in valid URL. Escapes all the characters
in the set "`# &#34;'&#96;&=%?:\n^^&#91;&#93;\\<>;,{|}()~$!+@`".

### url-encode ###
Encodes a complete URL, encoding the path component with `url-path-encode`.

### url-decode ###
Decodes a string encoded ith `url-encode`. Returns a fresh string.

### url-decode! ###
As `url-decode` but might return its argument.

### uri-encode ###
Encode a string, escaping all the characters in the set "` &#34;&#96;%\n^&#91;&#93;\\<>{|}`".

### uri-encode-component ###
Encode a string, escaping all the characters in the set "`# &#34;&#96;+=%?:\n^&#93;\\<>;/@&$,{|}"`".

### uri-decode-component ###
Decodes a string encoded with `uri-encode-component. Returns a fresh
string.

### uri-decode-component! ###
As `uri-decode-component` but might return its argument.

### www-form-urlencode ###
Encodes a list of arguments suitable for a www-form format of an HTTP
request.

### www-form-urldecode ###
Decodes a string encode with `www-form-urlencode`.

### x-www-form-urlencode ###
Encodes a list of arguments for the path component of a URL.

HTTP
----

