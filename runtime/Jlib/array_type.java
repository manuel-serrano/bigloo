/*=====================================================================*/
/*    .../prgm/project/bigloo/5.0.x/runtime/Jlib/array_type.java       */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Fri Dec 11 10:54:09 2026                          */
/*    Last change :  Sun Dec 20 20:14:07 2026 (serrano)                */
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
   public procedure alloc;
   public procedure copy;
   public procedure fill;
   public procedure ref;
   public procedure set;
   
   // constructor
   public array_type(symbol _name, procedure _alloc, procedure _copy, procedure _fill, procedure _ref, procedure _set) {
      this.name = _name;
      this.alloc = _alloc;
      this.copy = _copy;
      this.fill = _fill;
      this.ref = _ref;
      this.set = _set;
   }
}
