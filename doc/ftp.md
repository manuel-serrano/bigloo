<!--==================================================================-->
<!--    serrano/prgm/project/bigloo/5.0a/doc/string.md                -->
<!--    ----------------------------------------------------------    -->
<!--    Author      :  manuel serrano                                 -->
<!--    Creation    :  Mon Apr 13 10:38:02 2026                       -->
<!--    Last change :                                                 -->
<!--    Copyright   :  2026 manuel serrano                            -->
<!--    -----------------------------------------------------------   -->
<!--    FTP                                                           -->
<!--==================================================================-->

,(include "head.html")

,(implementation-path "../runtime/Unsafe/ftp.scm")
,(example-path "../test/src/ftp0.bgl")


FTP
===

The Bigloo ftp library supports ftp client requests.

> [!IMPORTANT] A module using FTP features must include in its declaration
> the clause `(library ftp)`. Example:

```bigloo
(module ftp-ex
  (library ftp)
```

When imported, the FTP library extends the input port protocol Bigloo
supports (see [I/O](./port.html) with:

  * `ftp:` Opens an `ftp` connection on `server` and open an input file
     on file `path`. Log in as anonymous.

    * `ftp://server/path`
    * `ftp://user:password@server/path`


Constructors
------------

### open-input-ftp-file ###
Returns an `input-port` able to deliver characters from a
remote file located on a FTP server.

