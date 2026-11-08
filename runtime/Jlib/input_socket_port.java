/*=====================================================================*/
/*    .../project/bigloo/5.0.x/runtime/Jlib/input_socket_port.java     */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Tue Dec  5 11:53:13 2000                          */
/*    Last change :  Fri Nov  6 19:01:37 2026 (serrano)                */
/*    Copyright   :  2000-26 Manuel Serrano                            */
/*    -------------------------------------------------------------    */
/*    JVM Socket input ports implementation.                           */
/*=====================================================================*/
package bigloo;
import bigloo.foreign;
import java.io.*;
import java.net.*;

/*---------------------------------------------------------------------*/
/*    input_socket_port                                                */
/*---------------------------------------------------------------------*/
public class input_socket_port extends input_port {
   public InputStream in;
   private Socket socket;

   // constructor
   public input_socket_port(final Socket s, final byte[] buf) {
      super("[socket]", buf);
      socket = s;
      InputStream is;
      
      try { 
	 is = socket.getInputStream();
      } catch(IOException _i) {
	 is = null;
      }

      in = is;
      if (in == null) {
	 foreign.fail("socket", "Cannot find socket input stream", this);
      }
   }

   // close
   public void close() {
      eof = true;
      other_eof = true;
      buffer = null;
      try {
	 in.close();
      } catch(Throwable _t) {
	 ;
      }
      super.close();
   }

   // rgc_charready
   public boolean rgc_charready() {
      try {
	 return ((forward+1) < bufpos) || (0 < in.available());
      } catch (final Exception _e) {
	 return false;
      }
   }
   
   // sysread
   public int sysread(byte[] buf, int bufpos, int size) {
      try {
         int n = in.read(buf, bufpos, size);

         if (n <= 0) {
            eof = true;
         }
         return n;
      } catch (IOException e) {
         eof = true;
         return -1;
      }
   }

   // bgl_input_port_clone
   public Object bgl_input_port_clone(input_port src) {
      super.bgl_input_port_clone(src);
      in = ((input_socket_port)src).in;
      socket = ((input_socket_port)src).socket;

      return this;
   }

   // timeout
   public int timeout() {
      try {
	 return socket.getSoTimeout() * 1000;
      } catch (SocketException e) {
	 return 0;
      }
   }

   // timeout_set
   public boolean timeout_set(int to) {
      try {
	 socket.setSoTimeout(to);
	 return true;
      } catch (Exception _e) {
	 return false;
      }
   }
}
