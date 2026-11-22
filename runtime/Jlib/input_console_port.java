/*=====================================================================*/
/*    .../bigloo/5.0.x/runtime/Jlib/input_console_port.java            */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Sat Nov  7 06:45:56 2026                          */
/*    Last change :  Sat Nov 21 10:56:55 2026 (serrano)                */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    Java console implementation                                      */
/*=====================================================================*/

/*---------------------------------------------------------------------*/
/*    package                                                          */
/*---------------------------------------------------------------------*/
package bigloo;
import java.io.*;

/*---------------------------------------------------------------------*/
/*    input_console_port                                               */
/*---------------------------------------------------------------------*/
public class input_console_port extends input_port {
   public InputStream in = System.in;

   // constructor
   public input_console_port(final byte[] buf) {
      super("[stdin]", buf);
   }

   // rgc_charready
   public boolean rgc_charready() {
      try {
         return ((forward+1) < bufpos) || (0 < in.available());
      } catch (final Exception _e) {
         return false;
      }
   }

   // reset_eof
   public boolean reset_eof() {
      eof= false;
      reset_console();
      return true;
   }

   // reset_console
   public final void reset_console() {
      matchstart = 0;
      matchstop = 0;
      bufpos = 1;
      lastchar = (byte)'\n';
   }

   // sysread
   public int sysread(byte[] buf, int bufpos, int size) {
      try {
         int n = in.read(buf, bufpos, size);

         if (n <= 0) {
            eof = true;
         }
         return n;
      } catch(IOException e) {
         eof = true;
         return -1;
      }
   }

   // clone
   public Object bgl_input_port_clone(input_port src) {
      super.bgl_input_port_clone(src);
      in = ((input_console_port)src).in;

      return this;
   }
   
}
