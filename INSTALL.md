Bigloo Installation Notice
--------------------------

Here is the procedure for compiling and installing BIGLOO on a Unix system.

Postscript and HTML version of the Bigloo documentation can be found at:
[http://www.inria.fr/indes/fp/Bigloo](http://www.inria.fr/indes/fp/Bigloo)


### Requirements

   - For all back-ends, Bigloo installation _requires_ GNU-make. 

   - For the JVM back-end, JDK 1.5 or more recent *and* the zip
   and jar tools are required.

   - It is recommended to enable a large stack size in order to compile
   Bigloo. Usually this can be done by a command such as:
   
     $ unlimit

   - Some Bigloo APIs require extra system libraries. For instance, the 
     SSL support requires a system development kit for SSL (the name of
     the package containing such development kit varies from one platform
     to another. For the sake of the example, under Linux Ubuntu, it is
     named `libssl-dev`).

   
### Summary

    $ ./configure
    $ make
    $ make test
    $ make install

On an AMD Ryzen 7955WX running Linux 6.18, this whole procedure lasts about 
2 to 3 minutes.

Here are detailed each of these steps.


### Configuring Bigloo


  -  Edit the `./configure` file and set `bindir`, `libdir`, `mandir`,
  `docdir` and `cc` variables (_none_ of these variables can be 
  changed once the installation process is initiated). Alternatively,
  instead of setting these `configure` variables, you may use the
  `--prefix` option.
     
  - Configure Bigloo for your machine by invoking:

    ./configure`
	
  - By default, the Bigloo installation process install a partial version
  of the development environment BEE. In order to enable a full support
  which contains the debugger and the profiler, it is needed to configure 
  Bigloo with the following option:
  
    ./configure <your-other-options>

  - Extra APIs can be enable or disabled at configuration time. When such an
  API is enabled, an associated Bigloo library will be compiled and 
  installed at the same location as the main Bigloo library.


### Compiling Bigloo

Type:

    make

In addition to the compiler, several tools are also compiled during
that step:

  - `bglafile`: the Bigloo Bigloo Module Association files generator.
  - `bglpp`: the Bigloo pretty printer.
  - `bgli`: the Bigloo interpreter.
  - `bglperf`: the Bigloo flame graph profiler.
  - `blgmem`: the Bigloo memory profiler.
  - `bgldemangle`: the Bigloo demandler.
  - `cigloo`: the Bigloo C interface compiler.
  - `higloo`: the Bigloo Jvm interface compiler.


### Testing Bigloo

Now Bigloo is ready to be used but if you want to make the
initial test, type:

    make test

The compilation will produce _warning_ messages on several files. 
The JVM execute will produce _error_ messages. This is normal 
(the recette tests the capacity of the compiler to emit
warning messages on suspicious expressions).

This entry will test *all* configured back-ends.


### Installing 

Type

    make install

__Note__: on some architecture you will be needing to tell the 
loader where to find the Bigloo shared library. This can be done 
two ways:

  - setting the shell `LD\_LIBRARY\_PATH` variable. 
  Note: on some systems the path for dynamic libraries is specified
  by another variable. In particular, on Mac OS X, the variable is
  `DYLD\_LIBRARY\_PATH`. For instance, using the default settings 
  one should use:
  
    export LD_LIBRARY_PATH=/usr/local/lib/bigloo/<VERSION>:$LD_LIBRARY_PATH

  - updating the `/etc/ld.so.conf` file (read by ldconfig man page).

This is _not_ required on Linux nor Digital Unix but it is _required_
on SunOs and Solaris.


### Testing Cigloo

   - To test Cigloo, go in the directory cigloo/Example and just type:
    make; ./ctest

   - Cigloo can be tested on a larger application. Go in the directory
   xlib` and read the `README` file.


   - Once Cigloo is tested, return to the top level directory `cd ../..`


### Uninstalling Bigloo

In order to uninstall Bigloo and the Bee, type:
  `make uninstall`


### Cleaning Bigloo

Once, installed, you can type:
    make clean
to remove all the useless files.


### Unconfiguring Bigloo

If you plan to re-install Bigloo on a new platform. Before performing
the all installation process (step 1 to 8) you must first remove the
current configuration. For this type:

    make distclean


