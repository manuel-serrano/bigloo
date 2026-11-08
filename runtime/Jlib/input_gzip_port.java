/*=====================================================================*/
/*    .../project/bigloo/5.0.x/runtime/Jlib/input_gzip_port.java       */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Sat Nov  7 18:56:21 2026                          */
/*    Last change :                                                    */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    Input gzip port                                                  */
/*=====================================================================*/

/*---------------------------------------------------------------------*/
/*    The package                                                      */
/*---------------------------------------------------------------------*/
package bigloo;

import java.io.*;

/*---------------------------------------------------------------------*/
/*    input_gzip_port                                                  */
/*---------------------------------------------------------------------*/
public class input_gzip_port extends input_procedure_port {
   public input_port input_port;
   
   public input_gzip_port(final procedure p, input_port inp, byte[] buf) {
      super(p, "[gzip]", buf);
      input_port = inp;
      in = p;
   }
   
   public Object bgl_input_port_clone(input_port src) {
      super.bgl_input_port_clone(src);
      input_port = ((input_gzip_port)src).input_port;

      return this;
   }
}

