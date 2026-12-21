/*=====================================================================*/
/*    serrano/prgm/project/bigloo/5.0.x/runtime/Clib/carray.c          */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Fri Dec 11 11:34:47 2026                          */
/*    Last change :  Mon Dec 21 08:37:51 2026 (serrano)                */
/*    Copyright   :  2026 Manuel Serrano                               */
/*    -------------------------------------------------------------    */
/*    Array implementation                                             */
/*=====================================================================*/
#include <bigloo.h>

/*---------------------------------------------------------------------*/
/*    obj_t                                                            */
/*    bgl_make_array_type ...                                          */
/*---------------------------------------------------------------------*/
BGL_RUNTIME_DEF obj_t
bgl_make_array_type(obj_t name,
                    obj_t (*alloc)(obj_t, obj_t),
                    obj_t (*copy)(obj_t, obj_t, obj_t, obj_t, obj_t, obj_t),
                    obj_t (*fill)(obj_t, obj_t, obj_t),
                    obj_t (*ref)(obj_t, obj_t, obj_t),
                    obj_t (*set)(obj_t, obj_t, obj_t, obj_t)) {
   obj_t tarray = GC_MALLOC(BGL_ARRAY_TYPE_SIZE);
   
   tarray->array_type.header = BGL_MAKE_HEADER(ARRAY_TYPE_TYPE, 0);
   tarray->array_type.name = name;
   tarray->array_type.alloc = alloc;
   tarray->array_type.copy = copy;
   tarray->array_type.fill = fill;
   tarray->array_type.ref = ref;
   tarray->array_type.set = set;

   return BOBJECT(tarray);
}

/*---------------------------------------------------------------------*/
/*    obj_t                                                            */
/*    bgl_make_array_literal ...                                       */
/*---------------------------------------------------------------------*/
BGL_RUNTIME_DEF obj_t
bgl_make_array_literal(obj_t name, obj_t value) {
   obj_t larray = GC_MALLOC(BGL_ARRAY_LITERAL_SIZE);
   
   larray->array_literal.header = BGL_MAKE_HEADER(ARRAY_LITERAL_TYPE, 0);
   larray->array_literal.name = name;
   larray->array_literal.value = value;

   return BOBJECT(larray);
}
   
/*---------------------------------------------------------------------*/
/*    BGL_RUNTIME_DEF obj_t                                            */
/*    bgl_make_array ...                                               */
/*---------------------------------------------------------------------*/
BGL_RUNTIME_DEF obj_t
bgl_make_array(obj_t atype, int sizeofel, int len) {
   obj_t array = GC_MALLOC(100 + BGL_ARRAY_SIZE + (len * sizeofel));

   array->array.header = BGL_MAKE_VECTOR_HEADER(array, ARRAY_TYPE, len);
   
#if BGL_VECTOR_LENGTH_FIELDP
   array->array.length = len;
#endif		

   array->array.atype = (struct bgl_array_type *)atype;
   return BOBJECT(array);
}
   
