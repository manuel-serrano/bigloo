/*=====================================================================*/
/*    .../bigloo/5.0.x/runtime/Jlib/input_procedure_port.java          */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Sat Nov  7 06:59:35 2026                          */
/*    Last change :                                                    */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    input procedure ports                                            */
/*=====================================================================*/

/*---------------------------------------------------------------------*/
/*    The package                                                      */
/*---------------------------------------------------------------------*/
package bigloo;
import java.io.*;

/*---------------------------------------------------------------------*/
/*    input_procedure_port                                             */
/*---------------------------------------------------------------------*/
public class input_procedure_port extends input_port {
   public procedure in;
   public byte[] pbuffer = null;
   int pbufpos = 0;

   // constructor
   public input_procedure_port(final procedure p, byte[] buf) {
      super("[procedure]", buf);
      in = p;
   }

   // constructor
   public input_procedure_port(final procedure p, String id, byte[] buf) {
      super(id, buf);
      in = p;
   }

   // rgc_charready
   public boolean rgc_charready() {
      return true;
   }

   // close
   public void close() {
      super.close();
      eof = true;
      other_eof = true;
   }

   
   // sysread
   public int sysread(byte[] b, int bufpos, int l) {
      byte[] buf = pbuffer;
      
      if (buf != null) {
         int p = pbufpos;
         int r = buf.length - p;

         if (r <= l) {
            System.arraycopy(buf, p, b, bufpos, r);
            pbuffer = null;
            pbufpos = 0;
            
            return r;
         } else {
            System.arraycopy(buf, p, b, bufpos, l);
            pbufpos += l;

            return l;
         }
      } else {
         Object nbuf = foreign.eval_funcall_0(this.in);

         if (nbuf instanceof byte[]) {
            pbuffer = (byte [])nbuf;
            return sysread(b, bufpos, l);
         } else if (nbuf == bigloo.foreign.BFALSE) {
            eof = true;
            return 0;
         } else {
            foreign.fail("input-procedure-port",
                         "Procedure result must be a string, or a char, or #f, or the eof-object",
                         this);
            return -1;
         }
      }
   }

   // bgl_input_port_clone
   public Object bgl_input_port_clone(input_port src) {
      super.bgl_input_port_clone(src);
      in = ((input_procedure_port)src).in;
      
      return this;
   }
}


