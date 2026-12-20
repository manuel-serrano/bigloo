/*=====================================================================*/
/*    .../project/bigloo/5.0.x/runtime/Jlib/array_literal.java         */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Fri Dec 11 10:54:09 2026                          */
/*    Last change :  Sun Dec 20 06:59:45 2026 (serrano)                */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    Implementation of array literal                                  */
/*=====================================================================*/
package bigloo;

import java.io.*;
import java.net.*;
import java.util.*;

import bigloo.symbol;

/*---------------------------------------------------------------------*/
/*    array_literal                                                    */
/*---------------------------------------------------------------------*/
public class array_literal extends obj {
   public symbol name;
   public Object value;
   
   // constructor
   public array_literal(symbol _name, Object _value) {
      this.name = _name;
      this.value = _value;
   }
}
