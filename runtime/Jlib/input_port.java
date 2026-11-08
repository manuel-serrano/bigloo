/*=====================================================================*/
/*    .../prgm/project/bigloo/5.0.x/runtime/Jlib/input_port.java       */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Thu Apr 30 08:19:05 2026                          */
/*    Last change :  Sat Nov  7 05:40:23 2026 (serrano)                */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    Java input ports.                                                */
/*=====================================================================*/
package bigloo;
import java.io.*;

/*---------------------------------------------------------------------*/
/*    input_port ...                                                   */
/*---------------------------------------------------------------------*/
public abstract class input_port extends obj {
   public String name;
   public int filepos = 0;
   public int fillbarrier = -1;
   public long length = -1;
   public boolean eof = false;
   public boolean other_eof = false;
   public int matchstart = 0;
   public int matchstop = 0;
   public int forward = 0;
   public byte lastchar = (byte)'\n';
   public int bufpos = 0;
   public byte[] buffer;
   public Object chook = bigloo.foreign.BUNSPEC;
   public Object userseek = bigloo.foreign.BUNSPEC;

   public input_port(final String name, final byte[] buf) {
      this.name = name;
      buffer = buf;
   }

   public void close() {
      if(chook instanceof procedure) {
	 ((procedure)chook).funcall1(this);
      }
   }

   public abstract boolean rgc_charready();

   public boolean reset_eof() {
      return false;
   }

/*    public abstract boolean rgc_fill_buffer() throws IOException;    */
/*                                                                     */
/*    final void rgc_enlarge_buffer_size(int nsize) {                  */
/*       final int bufsize= this.buffer.length;                        */
/*                                                                     */
/*       if (nsize < bufsize) return;                                  */
/*                                                                     */
/*       final byte[] obuffer= buffer;                                 */
/*       final byte[] nbuffer= new byte[nsize];                        */
/*                                                                     */
/*       for (int i= 0 ; i < bufsize ; ++i) {                          */
/* 	 nbuffer[i]= obuffer[i];                                       */
/*       }                                                             */
/*       buffer= nbuffer;                                              */
/*                                                                     */
/*    }                                                                */

   Object bgl_input_port_seek(final int pos) throws IOException {
      return bigloo.foreign.BFALSE;
   }

   Object bgl_input_port_reopen() throws IOException {
      return bigloo.foreign.BFALSE;
   }

   public Object bgl_input_port_clone(input_port src) {
      filepos = src.filepos;
      fillbarrier = src.fillbarrier;
      length = src.length;
      eof = src.eof;
      other_eof = src.other_eof;
      matchstart = src.matchstart;
      matchstop = src.matchstop;
      forward = src.forward;
      lastchar = src.lastchar;
      bufpos = src.bufpos;
      buffer = src.buffer;
      chook = src.chook;

      return this;
   }

   public int timeout() {
      return -1;
   }
   
   public boolean timeout_set(int to) {
      return false;
   }

   // sysread
   public abstract int sysread(byte[] buf, int bufpos, int size);
      
   // rgc_fillsize_buffer
   final boolean rgc_fillsize_buffer(byte[] buf, int bufpos, int size) {
      int fb = fillbarrier;

      if (fb == 0) {
         return false;
      }

      if ((fb > 0) && (size > fb)) size = fb;

      int r = sysread(buf, bufpos, size);

      if (r > 0) {
         if (fb > 0) {
            fillbarrier = (fb - r);
         }

         this.bufpos = (bufpos + r);
         return true;
      } else {
         return false;
      }
   }
   
   // rgc_fill_buffer
   public boolean rgc_fill_buffer() {
      int bufsize = this.buffer.length;
      int matchstart = this.matchstart;

      while (true) {
         if (bufpos < bufsize) {
            return rgc_fillsize_buffer(this.buffer, bufpos, bufsize - bufpos);
         } else if (matchstart > 0) {
            rgc_shift_buffer();
         } else {
            rgc_double_buffer();
            bufsize = buffer.length;
         }
      }
   }

   // rgc_double_buffer
   public final void rgc_double_buffer() {
      final int bufsiz = buffer.length;
      final byte[] newbuf = new byte[bufsiz * 2];

      System.arraycopy(buffer, 0, newbuf, 0, bufsiz);
      buffer = newbuf;
   }
   
   // rgc_shift_buffer
   public final void rgc_shift_buffer() {
      final byte[] buf = this.buffer;
      
      this.lastchar = buf[matchstart - 1];
      System.arraycopy(buf, matchstart, buf, 0, bufpos - matchstart);

      bufpos -= matchstart;
      this.matchstop -= matchstart;
      this.forward -= matchstart;
      this.matchstart = 0;
   }

   // write
   public void write(final output_port p) {
      p.write("[PORT " + name + " @" + filepos + "-" + matchstart + "." + forward + "." + matchstop + "-" + buffer.length + "." + bufpos + "]");
   }

}
