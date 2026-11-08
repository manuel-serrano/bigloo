/*=====================================================================*/
/*    .../project/bigloo/5.0.x/runtime/Jlib/input_file_port.java       */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Sat Nov  7 05:51:29 2026                          */
/*    Last change :                                                    */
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
      
/*    // rgc_fillsize_buffer                                           */
/*    final boolean rgc_size_fill_file_buffer(int bufpose, final int  size) */
/*       throws IOException {                                          */
/*       final int nbread = in.read(buffer, bufpose, size);            */
/*                                                                     */
/*       if (nbread == -1) {                                           */
/*          eof = true;                                                */
/*       } else {                                                      */
/*          bufpose += nbread;                                         */
/*       }                                                             */
/*                                                                     */
/*       this.bufpos = bufpose;                                        */
/*                                                                     */
/*       if (nbread <= 0) {                                            */
/*          return false;                                              */
/*       } else {                                                      */
/*          return true;                                               */
/*       }                                                             */
/*    }                                                                */
/*                                                                     */
/*    // rgc_fill_buffer                                               */
/*    public boolean rgc_fill_buffer() throws IOException {            */
/*       final byte[] buf = this.buffer;                               */
/*       final int bufsize = buf.length;                               */
/*       final int matchstart = this.matchstart;                       */
/*                                                                     */
/*       if (bufpos < bufsize) {                                       */
/*          return rgc_fillsize_buffer(buf, bufpos, bufsize - bufps);  */
/*       } else                                                        */
/*          if (matchstart > 0) {                                      */
/*             rgc_shift_buffer();                                     */
/*             // we shift the buffer left and we fill the buffer *}   */
/*             final int movesize = bufpos - matchstart;               */
/*                                                                     */
/*             for (int i= 0 ; i < movesize ; ++i)                     */
/*                buffer[i] = buffer[matchstart+i];                    */
/*                                                                     */
/*             bufpos -= matchstart;                                   */
/*             this.matchstart = 0;                                    */
/*             this.matchstop -= matchstart;                           */
/*             this.forward -= matchstart;                             */
/*             this.lastchar = buffer[matchstart-1];                   */
/*                                                                     */
/*             return rgc_size_fill_file_buffer(bufpos, bufsize-bufpos); */
/*          }                                                          */
/*    }                                                                */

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
