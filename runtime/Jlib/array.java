/*=====================================================================*/
/*    serrano/prgm/project/bigloo/5.0.x/runtime/Jlib/array.java        */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Fri Dec 11 10:54:09 2026                          */
/*    Last change :  Fri Dec 18 16:49:14 2026 (serrano)                */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    Implementation of arrays                                         */
/*=====================================================================*/
package bigloo;

import java.io.*;
import java.net.*;
import java.util.*;

/*---------------------------------------------------------------------*/
/*    array                                                            */
/*---------------------------------------------------------------------*/
public abstract class array extends obj {
   public array_type atype;
   
   // constructor
   public array() {
   }

   // length
   public abstract int length();
   
}
