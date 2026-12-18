/*=====================================================================*/
/*    .../prgm/project/bigloo/5.0.x/runtime/Jlib/array_type.java       */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Fri Dec 11 10:54:09 2026                          */
/*    Last change :  Fri Dec 18 16:23:04 2026 (serrano)                */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    Implementation of array types                                    */
/*=====================================================================*/
package bigloo;

import java.io.*;
import java.net.*;
import java.util.*;

import bigloo.procedure;
import bigloo.symbol;

/*---------------------------------------------------------------------*/
/*    array_type                                                       */
/*---------------------------------------------------------------------*/
public class array_type extends obj {
   public symbol name;
   public procedure fill;
   public procedure ref;
   
   // constructor
   public array_type(symbol _name, procedure _fill, procedure _ref) {
      this.name = _name;
      this.fill = _fill;
      this.ref = _ref;
   }
}
