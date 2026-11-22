/*=====================================================================*/
/*    .../project/bigloo/5.0.x/runtime/Jlib/input_file_port.java       */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Sat Nov  7 05:51:29 2026                          */
/*    Last change :  Sat Nov 21 10:56:11 2026 (serrano)                */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    input file implementation                                        */
/*=====================================================================*/

package bigloo;

import java.io.*;

/*---------------------------------------------------------------------*/
/*    input_file_port                                                  */
/*---------------------------------------------------------------------*/
public class input_file_port extends input_port {
   public RandomAccessFile in;

   // constructor
   public input_file_port(final byte[] file, final byte[] buf)
      throws IOException {
      super(new String(file), buf);
      in = new RandomAccessFile(new String(file), "r");
      length = foreign.bgl_file_size(file);
   }

   // close
   public void close() {
      eof = true;
      other_eof = true;
      try {
         in.close();
      } catch(Throwable _t) {
         ;
      }
      super.close();
   }

   // rgc_charready
   public boolean rgc_charready() {
      if (eof || other_eof)
         return false;

      try {
         return ((forward+1) < bufpos) || (in.getFilePointer() < in.length());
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
      } catch(IOException e) {
         eof = true;
         return -1;
      }
   }

   // bgl_input_port_seek
   Object bgl_input_port_seek(final int  pos) throws IOException {
      in.seek(pos);

      filepos = pos;
      eof = false;
      matchstart = 0;
      matchstop = 0;
      forward = 0;
      bufpos = 0;
      lastchar = (byte)'\n';

      return bigloo.foreign.BTRUE;
   }

   // bgl_input_port_reopen
   Object bgl_input_port_reopen() throws IOException {
      in.close();

      in= new RandomAccessFile(name, "r");

      filepos = 0;
      eof = false;
      matchstart = 0;
      matchstop = 0;
      forward = 0;
      bufpos = 0;
      lastchar = (byte)'\n';

      return bigloo.foreign.BTRUE;
   }

   // bgl_input_port_clone
   public Object bgl_input_port_clone(input_port src) {
      super.bgl_input_port_clone(src);
      in = ((input_file_port)src).in;

      return this;
   }
   
   // write
   public void write(final output_port  p) {
      p.write("#<input_file_port:" + name + ">");
   }
}
