/*=====================================================================*/
/*    serrano/prgm/project/bigloo/5.0.x/runtime/Jlib/mmap.java         */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Wed Oct  7 11:25:14 2026                          */
/*    Last change :  Sun Dec 13 06:30:22 2026 (serrano)                */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    mmap java implementation                                         */
/*=====================================================================*/

/*---------------------------------------------------------------------*/
/*    package                                                          */
/*---------------------------------------------------------------------*/
package bigloo;

import java.util.*;
import java.io.*;
import java.nio.*;
import java.nio.channels.*;

/*---------------------------------------------------------------------*/
/*    mmap ...                                                         */
/*---------------------------------------------------------------------*/
public class mmap extends obj {
   public byte[] name;
   public InputStream in = null;
   public OutputStream out = null;
   public MappedByteBuffer map;
   public long len;
   public long rp, wp;
   FileChannel fc;
   RandomAccessFile raf;

   protected mmap() {
      rp = 0; wp = 0;
   }
   
   public mmap(String resource) {
      try {
	 map = null;
         in = foreign.class.getClassLoader().getResourceAsStream(resource.replace ('\\', '/'));
	 name = resource.getBytes();
	 rp = 0; wp = 0;
	 len = in.available();
      } catch (FileNotFoundException e) {
	 foreign.fail("mmap", "Resource not found", resource);
      } catch (IOException e) {
	 foreign.fail("mmap", "Cannot mmap resource", resource);
      } 
   }
   
   public mmap(final byte[] file, boolean r, boolean w) {
      try {
	 name = file;
	 raf = new RandomAccessFile(
            new String (file), (r && w) ? "rw" : (r?"r":"w"));
	 fc = raf.getChannel();
	 len = raf.length();
	 in = null;
	 
	 if (r && w) {
	    map = fc.map(FileChannel.MapMode.READ_WRITE, 0, len);
	 } else if (r) {
            map = fc.map(FileChannel.MapMode.READ_ONLY, 0, len);
         } else {
            map = fc.map(FileChannel.MapMode.READ_WRITE, 0, len);
	 }
	 
	 map.load();
	 
	 rp = 0; wp = 0;
      } catch (FileNotFoundException e) {
	 foreign.fail("mmap", "File not found", file);
      } catch (IOException e) {
	 foreign.fail("mmap", "Cannot mmap file", file);
      }
   }

   public mmap(FileInputStream in, byte[] name, boolean r, boolean w) {
      // not directly used by the Bigloo runtime but to enable
      // third party libraries or applications
      this.name = name;
      this.in = in;
      
      try {
	 raf = null;
	 fc = in.getChannel();

         if (fc != null) {
            len = fc.size();
            in = null;
	 
            if (r && w) {
               map = fc.map(FileChannel.MapMode.READ_WRITE, 0, len);
            } else if (r) {
               map = fc.map(FileChannel.MapMode.READ_ONLY, 0, len);
            } else {
               map = fc.map(FileChannel.MapMode.READ_WRITE, 0, len);
            }
	 
            rp = 0; wp = 0;
         } else {
            foreign.fail("mmap", "Cannot mmap input stream", name);
         }
      } catch (IOException e) {
         foreign.fail("mmap", "Cannot mmap input stream", name);	 
      }
   }

   public mmap(FileOutputStream out, byte[] name, boolean r, boolean w) {
      // not directly used by the Bigloo runtime but to enable
      // third party libraries or applications
      this.name = name;
      this.out = out;
      
      try {
	 raf = null;
	 fc = out.getChannel();

         if (fc != null) {
            len = fc.size();
            out = null;
	 
            if (r && w) {
               map = fc.map(FileChannel.MapMode.READ_WRITE, 0, len);
            } else if (r) {
               map = fc.map(FileChannel.MapMode.READ_ONLY, 0, len);
            } else {
               map = fc.map(FileChannel.MapMode.READ_WRITE, 0, len);
            }
	 
            rp = 0; wp = 0;
         } else {
            foreign.fail("mmap", "Cannot mmap output stream", name);
         }
      } catch (IOException e) {
         foreign.fail("mmap", "Cannot mmap output stream", name);	 
      }
   }

   public Object close() {
      
      if (in != null) {
	 try {
	    in.close();
	 } catch (IOException _i) {
	    return bbool.faux;
	 }

	 in = null;
      }
      
      if (out != null) {
	 try {
	    out.close();
	 } catch (IOException _i) {
	    return bbool.faux;
	 }

	 out = null;
      }
      
      if (map != null) {
	 map = null;
	 try {
	    fc.close();
            if (raf != null) {
               raf.close();
               raf = null;
            }
	 } catch (IOException _i) {
	    return bbool.faux;
	 }

	 return bbool.vrai;
      }

      return bbool.faux;
   }
   
   public int get(long i) {
      try {
	 if (in != null) {
	    if (i != rp) {
	       if (i > rp) {
		  in.skip (rp - i);
	       } else {
		  in.close();
                  in = foreign.class.getClassLoader().getResourceAsStream (new String (name));
		  in.skip (i);
	       }
	    }

	    rp = i + 1;
	    return (in.read() & 0xff);
	 } else {
	    foreign.fail("mmap-ref", "write only mmap", this);
	    return 0;
	 }
      } catch (IOException _i) {
	 return 0;
      }
   }

   public void put (long i, byte c) {
      ;
   }
   
   public void write (final output_port p) {
      p.write("#<mmap:" + new String(name) + ":" + len + ">");
   }
}
