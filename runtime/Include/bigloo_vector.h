/*=====================================================================*/
/*    .../project/bigloo/5.0.x/runtime/Include/bigloo_vector.h         */
/*    -------------------------------------------------------------    */
/*    Author      :  Manuel Serrano                                    */
/*    Creation    :  Sat Mar  5 08:05:01 2016                          */
/*    Last change :  Mon Dec 21 08:39:33 2026 (serrano)                */
/*    Copyright   :  2016-26 Manuel Serrano                            */
/*    -------------------------------------------------------------    */
/*    Bigloo VECTORs                                                   */
/*=====================================================================*/
#ifndef BIGLOO_VECTOR_H 
#define BIGLOO_VECTOR_H

/*---------------------------------------------------------------------*/
/*    Does someone really wants C++ here?                              */
/*---------------------------------------------------------------------*/
#ifdef __cplusplus
extern "C" {
#endif
#ifdef __cplusplus_just_for_emacs_indent
}
#endif

/*---------------------------------------------------------------------*/
/*    extern                                                           */
/*---------------------------------------------------------------------*/
BGL_RUNTIME_DECL obj_t create_vector(long);
BGL_RUNTIME_DECL obj_t create_vector_uncollectable(long);
BGL_RUNTIME_DECL obj_t make_vector(long len, obj_t);
BGL_RUNTIME_DECL obj_t make_vector_uncollectable(long, obj_t);
BGL_RUNTIME_DECL obj_t bgl_fill_vector(obj_t, long, long, obj_t);
BGL_RUNTIME_DECL obj_t fill_vector(obj_t, long, obj_t);
BGL_RUNTIME_DECL obj_t bgl_saw_vector_copy(obj_t);

/*---------------------------------------------------------------------*/
/*    BGL_VECTOR_LENGTH_FIELDP ...                                     */
/*---------------------------------------------------------------------*/
#if (defined(TAG_VECTOR))
#  define BGL_VECTOR_LENGTH_FIELDP 1
#else
#  define BGL_VECTOR_LENGTH_FIELDP (BGL_HEADER_DATA_BIT_SIZE == 0)
#endif

/*---------------------------------------------------------------------*/
/*    bgl_vector ...                                                   */
/*---------------------------------------------------------------------*/
struct bgl_vector {
#if (!defined(TAG_VECTOR))
   header_t header;
#endif
#if BGL_VECTOR_LENGTH_FIELDP
   unsigned long length;
#endif
   obj_t obj0;
};             

struct bgl_tvector {
   header_t header;
   unsigned long length;
   obj_t descr;
};

struct bgl_hvector {
   header_t header;
   unsigned long length;
};

struct bgl_array {
   header_t header;
   struct bgl_array_type *atype;
#if BGL_VECTOR_LENGTH_FIELDP
   unsigned long length;
#endif
};

struct bgl_array_type {
   header_t header;
   union scmobj *name;
   obj_t (*alloc)(obj_t, obj_t);
   obj_t (*copy)(obj_t, obj_t, obj_t, obj_t, obj_t, obj_t);
   obj_t (*fill)(obj_t, obj_t, obj_t);
   obj_t (*ref)(obj_t, obj_t, obj_t);
   obj_t (*set)(obj_t, obj_t, obj_t, obj_t);
};

struct bgl_array_literal {
   header_t header;
   union scmobj *name;
   union scmobj *value;
};

#define VECTOR_SIZE (sizeof(struct bgl_vector))
#define TVECTOR_SIZE (sizeof(struct bgl_tvector))
#define HVECTOR_SIZE (sizeof(struct bgl_hvector))
#define BGL_ARRAY_SIZE (sizeof(struct bgl_array))
#define BGL_ARRAY_TYPE_SIZE (sizeof(struct bgl_array_type))
#define BGL_ARRAY_LITERAL_SIZE (sizeof(struct bgl_array_literal))

#define VECTOR(o) CVECTOR(o)->vector
#define TVECTOR(tv) CREF(tv)->tvector
#define HVECTOR(o) CREF(o)->hvector
#define BGL_ARRAY(o) CREF(o)->array
#define BGL_ARRAY_TYPE(o) CREF(o)->array_type
#define BGL_ARRAY_LITERAL(o) CREF(o)->array_literal

/*---------------------------------------------------------------------*/
/*    tagging                                                          */
/*---------------------------------------------------------------------*/
#if (defined(TAG_VECTOR))
#   define BVECTOR(p) BGL_BPTR((obj_t)((long)p + TAG_VECTOR))
#   define CVECTOR(p) BGL_CPTR((obj_t)((unsigned long)p - TAG_VECTOR))
#   define BGL_VECTORP(c) BGL_TAGGED_PTRP(c, TAG_VECTOR, TAG_MASK)
#else
#   define BVECTOR(p) BREF(p)
#   define CVECTOR(p) BGL_CPTR((obj_t)((unsigned long)(p) - TAG_POINTER))
#   define BGL_VECTORP(c) (POINTERP(c) && (TYPE(c) == VECTOR_TYPE))
#endif

#define VECTORP(o) BGL_VECTORP(o)

#define TVECTORP(o) (POINTERP(o) && (TYPE(o) == TVECTOR_TYPE))
#define BGL_HVECTORP(v) \
    (POINTERP(v) \
     && (TYPE(v) >= S8VECTOR_TYPE) \
     && (TYPE(v) <= F64VECTOR_TYPE))

#define BGL_ARRAY_TYPEP(o) (POINTERP(o) && (TYPE(o) == ARRAY_TYPE_TYPE))
#define BGL_ARRAY_LITERALP(o) (POINTERP(o) && (TYPE(o) == ARRAY_LITERAL_TYPE))
#define BGL_ARRAYP(o) (POINTERP(o) && (TYPE(o) == ARRAY_TYPE))
#define BGL_ARRAYOFP(o, at) (BGL_ARRAY(o)->type == at)

/* VECTOR_SIZE_TAG is used by the Camloo compiler for representing */
/* structures. For Camloo it must be set to 8.                     */
//#define VECTOR_SIZE_TAG_NB_BIT 8
#define VECTOR_SIZE_TAG_NB_BIT 0

/*---------------------------------------------------------------------*/
/*    BGL_MAKE_VECTOR_HEADER ...                                       */
/*---------------------------------------------------------------------*/
#if BGL_VECTOR_LENGTH_FIELDP
#  define BGL_MAKE_VECTOR_HEADER(_v, _t, _l) \
     (_v->vector.length = _l, BGL_MAKE_HEADER(_t, 0))
#else
#  define BGL_MAKE_VECTOR_HEADER(_v, _t, _l) \
     BGL_MAKE_HEADER(_t, _l)
#endif

/*---------------------------------------------------------------------*/
/*    alloc                                                            */
/*---------------------------------------------------------------------*/
#define FREE_VECTOR_UNCOLLECTABLE(v) GC_FREE(CVECTOR(v))
   
/*---------------------------------------------------------------------*/
/*    vector api                                                       */
/*---------------------------------------------------------------------*/
#define VECTOR_REF(v, i) ((&(VECTOR(v).obj0))[i])
#define VECTOR_SET(v, i, o) BASSIGN(VECTOR_REF(v, i), o, v)

#if BGL_VECTOR_LENGTH_FIELDP
#  define BGL_VLENGTH(_v) (VECTOR(_v).length)
#  define BGL_VLENGTH_SET(_v, _l) (VECTOR(_v).length = _l)
#else
#  define BGL_VLENGTH(_v) BGL_HEADER_FULLSIZE(CVECTOR(_v)->header)
#  define BGL_VLENGTH_SET(_v, _l) (((obj_t)COBJECT(_v))->header = BGL_MAKE_HEADER(VECTOR_TYPE, _l))
#endif

#define VECTOR_LENGTH(_v) BGL_VLENGTH(_v)
#define VECTOR_LENGTH_SET(_v, _l) BGL_VLENGTH_SET(_v, _l)

#define VECTOR_TAG_SET(v, tag) (BUNSPEC)
#define VECTOR_TAG(v) (0)

#if BGL_VECTOR_LENGTH_FIELDP
#  define BGL_VECTOR_SHRINK(v, l) \
     ((l >= 0 && l < BGL_VLENGTH(v)) ? VECTOR(v).length = (l), v : v)
#else
#  define BGL_ARRAY_FULLSIZE_SET(_v, _l) \
     (((obj_t)COBJECT(_v))->header = BGL_MAKE_HEADER(VECTOR_TYPE, _l))
#  define BGL_VECTOR_SHRINK(_v, _l) \
     ((_l >= 0 && _l < BGL_VLENGTH(_v)) ? BGL_ARRAY_FULLSIZE_SET(_v, _l), _v : _v)
#endif

#define BGL_VECTOR_BLIT(fun, dest, src, destidx, srcidx, size) \
   (fun(&(VECTOR_REF(dest, destidx)), &(VECTOR_REF(src, srcidx)), size * sizeof(obj_t)), dest)

#define BGL_VECTOR_BLIT_NO_OVERLAP(dest, src, destidx, srcidx, size) \
   BGL_VECTOR_BLIT(memcpy, dest, src, destidx, srcidx, size)
#define BGL_VECTOR_BLIT_OVERLAP(dest, src, destidx, srcidx, size) \
   BGL_VECTOR_BLIT(memmove, dest, src, destidx, srcidx, size)

/*---------------------------------------------------------------------*/
/*    Typed vectors                                                    */
/*---------------------------------------------------------------------*/
#define BGL_CREATE_TVECTOR_START(aux, len, itype) \
   static struct { __CNST_ALIGN header_t header; \
		   unsigned long length; \
		   obj_t descr; \
		   itype items[len]; } \
      aux = { __CNST_FILLER BGL_MAKE_HEADER(TVECTOR_TYPE, 0), len, 0L,

#if BGL_CNST_TWO_STEPS_INIT
#  define BGL_CREATE_TVECTOR_STOP(name, aux) \
   }; static obj_t name = 0L
#  define BGL_BIND_TVECTOR(name, aux) \
      name = BREF(&(aux.header))
#else
#  define BGL_CREATE_TVECTOR_STOP(name, aux) \
      }; static obj_t name = BREF(&(aux.header))
#  define BGL_BIND_TVECTOR(name, aux)
#endif

#define DEFINE_TVECTOR_START(aux, len, itype) \
   BGL_CREATE_TVECTOR_START(aux, len, itype)
	      
#define DEFINE_TVECTOR_STOP(name, aux) \
   BGL_CREATE_TVECTOR_STOP(name, aux)

#ifdef __GNUC__
# define ALLOCATE_TVECTOR_MALLOC(MALLOC, _item_name, _item_type, _len, _descr)   \
    ({obj_t an_object;                                                 \
      an_object = MALLOC(sizeof(struct bgl_tvector_of_##_item_name)    \
                         +                                             \
                         ((_len-1) * sizeof(_item_type))),             \
     (an_object->tvector).header = BGL_MAKE_HEADER(TVECTOR_TYPE, 0),   \
     (an_object->tvector).length = _len,                             \
     (an_object->tvector).descr = _descr,                            \
       (BREF(an_object)); })
#else
# define ALLOCATE_TVECTOR_MALLOC(MALLOC, _item_name, _item_type, _len, _descr)   \
    (an_object = MALLOC(sizeof(struct bgl_tvector_of_##_item_name)     \
                        +                                              \
                        ((_len-1) * sizeof(_item_type))),              \
    (an_object->tvector).header = BGL_MAKE_HEADER(TVECTORYPE, 0),    \
    (an_object->tvector).length = _len,                              \
    (an_object->tvector).descr = _descr,                             \
       (BREF(an_object)))
#endif

#define ALLOCATE_TVECTOR(_item_name, _item_type, _len, _descr)   \
   ALLOCATE_TVECTOR_MALLOC(GC_MALLOC, _item_name, _item_type, _len, _descr)
#define ALLOCATE_ATOMIC_TVECTOR(_item_name, _item_type, _len, _descr)   \
   ALLOCATE_TVECTOR_MALLOC(GC_MALLOC_ATOMIC, _item_name, _item_type, _len, _descr)

#define TVECTOR_ID(tv) TVECTOR(tv).id
#define TVECTOR_ID_SET(tv, _id_) (TVECTOR_ID(tv) = _id_, BUNSPEC)

#define TVECTOR_LENGTH(tv) TVECTOR(tv).length
#define TVECTOR_DESCR(tv) TVECTOR(tv).descr
#define TVECTOR_DESCR_SET(tv, _d_) (TVECTOR_DESCR(tv) = _d_, BUNSPEC)

#define TVECTOR_REF(it, tv, o) \
      (&(((struct bgl_tvector_of_##it *) \
       CREF(tv))->el0))[o]
   
#define TVECTOR_SET(it, tv, o, v) \
     (TVECTOR_REF(it, tv, o) = (v), BUNSPEC)

/*---------------------------------------------------------------------*/
/*    HVECTOR                                                          */
/*---------------------------------------------------------------------*/
#define STVECTOR(o, type) \
   ((struct { header_t header; unsigned long length; type obj[]; } *)(CREF(o)))
   
#define BGL_HVECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_S8VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_U8VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_S16VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_U16VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_S32VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_U32VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_S64VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_U64VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_F32VECTOR_LENGTH(v) (HVECTOR(v).length)
#define BGL_F64VECTOR_LENGTH(v) (HVECTOR(v).length)

#define BGL_HVECTOR_IDENT(v) (TYPE(v) - S8VECTOR_TYPE)
   
#define BGL_S8VECTORP(v) (POINTERP(v) && (TYPE(v) == S8VECTOR_TYPE))
#define BGL_U8VECTORP(v) (POINTERP(v) && (TYPE(v) == U8VECTOR_TYPE))
#define BGL_S16VECTORP(v) (POINTERP(v) && (TYPE(v) == S16VECTOR_TYPE))
#define BGL_U16VECTORP(v) (POINTERP(v) && (TYPE(v) == U16VECTOR_TYPE))
#define BGL_S32VECTORP(v) (POINTERP(v) && (TYPE(v) == S32VECTOR_TYPE))
#define BGL_U32VECTORP(v) (POINTERP(v) && (TYPE(v) == U32VECTOR_TYPE))
#define BGL_S64VECTORP(v) (POINTERP(v) && (TYPE(v) == S64VECTOR_TYPE))
#define BGL_U64VECTORP(v) (POINTERP(v) && (TYPE(v) == U64VECTOR_TYPE))
#define BGL_F32VECTORP(v) (POINTERP(v) && (TYPE(v) == F32VECTOR_TYPE))
#define BGL_F64VECTORP(v) (POINTERP(v) && (TYPE(v) == F64VECTOR_TYPE))

#define BGL_SVECTOR_TO_PTR(v) (&(STVECTOR(v, void *)->obj[0]))

#define BGL_S8VREF(v, i) (&(STVECTOR(v, int8_t)->obj[0]))[i]
#define BGL_S8VSET(v, i, o) (BGL_S8VREF(v, i) = o, BUNSPEC)
#define BGL_U8VREF(v, i) (&(STVECTOR(v, uint8_t)->obj[0]))[i]
#define BGL_U8VSET(v, i, o) (BGL_S8VREF(v, i) = o, BUNSPEC)

#define BGL_S16VREF(v, i) (&(STVECTOR(v, int16_t)->obj[0]))[i]
#define BGL_S16VSET(v, i, o) (BGL_S16VREF(v, i) = o, BUNSPEC)
#define BGL_U16VREF(v, i) (&(STVECTOR(v, uint16_t)->obj[0]))[i]
#define BGL_U16VSET(v, i, o) (BGL_S16VREF(v, i) = o, BUNSPEC)

#define BGL_S32VREF(v, i) (&(STVECTOR(v, int32_t)->obj[0]))[i]
#define BGL_S32VSET(v, i, o) (BGL_S32VREF(v, i) = o, BUNSPEC)
#define BGL_U32VREF(v, i) (&(STVECTOR(v, uint32_t)->obj[0]))[i]
#define BGL_U32VSET(v, i, o) (BGL_U32VREF(v, i) = o, BUNSPEC)

#define BGL_S64VREF(v, i) (&(STVECTOR(v, int64_t)->obj[0]))[i]
#define BGL_S64VSET(v, i, o) (BGL_S64VREF(v, i) = o, BUNSPEC)
#define BGL_U64VREF(v, i) (&(STVECTOR(v, uint64_t)->obj[0]))[i]
#define BGL_U64VSET(v, i, o) (BGL_U64VREF(v, i) = o, BUNSPEC)

#define BGL_F32VREF(v, i) (&(STVECTOR(v, float)->obj[0]))[i]
#define BGL_F32VSET(v, i, o) (BGL_F32VREF(v, i) = o, BUNSPEC)

#define BGL_F64VREF(v, i) (&(STVECTOR(v, double)->obj[0]))[i]
#define BGL_F64VSET(v, i, o) (BGL_F64VREF(v, i) = o, BUNSPEC)

#define BGL_XXX_U8VREF(v, i, type) \
   (*((type *)(&BGL_S8VREF(v, i))))
#define BGL_XXX_U8VSET(v, i, o, type) \
   (*((type *)(&BGL_S8VREF(v, i))) = (o), BUNSPEC)
   
#define BGL_S16_U8VREF(v, i) BGL_XXX_U8VREF(v, i, int16_t)
#define BGL_S16_U8VSET(v, i, o) BGL_XXX_U8VSET(v, i, o, int16_t)
#define BGL_U16_U8VREF(v, i) BGL_XXX_U8VREF(v, i, uint16_t)
#define BGL_U16_U8VSET(v, i, o) BGL_XXX_U8VSET(v, i, o, uint16_t)
   
#define BGL_S32_U8VREF(v, i) BGL_XXX_U8VREF(v, i, int32_t)
#define BGL_S32_U8VSET(v, i, o) BGL_XXX_U8VSET(v, i, o, int32_t)
#define BGL_U32_U8VREF(v, i) BGL_XXX_U8VREF(v, i, uint32_t)
#define BGL_U32_U8VSET(v, i, o) BGL_XXX_U8VSET(v, i, o, uint32_t)
   
#define BGL_S64_U8VREF(v, i) BGL_XXX_U8VREF(v, i, int64_t)
#define BGL_S64_U8VSET(v, i, o) BGL_XXX_U8VSET(v, i, o, int64_t)
#define BGL_U64_U8VREF(v, i) BGL_XXX_U8VREF(v, i, uint64_t)
#define BGL_U64_U8VSET(v, i, o) BGL_XXX_U8VSET(v, i, o, uint64_t)
   
#define BGL_F32_U8VREF(v, i) BGL_XXX_U8VREF(v, i, float)
#define BGL_F32_U8VSET(v, i, o) BGL_XXX_U8VSET(v, i, o, float)
   
#define BGL_F64_U8VREF(v, i) BGL_XXX_U8VREF(v, i, double)
#define BGL_F64_U8VSET(v, i, o) BGL_XXX_U8VSET(v, i, o, double)
   
BGL_RUNTIME_DECL obj_t alloc_hvector(int, int, int);
   
#define BGL_ALLOC_S8VECTOR(len) \
   alloc_hvector(len, sizeof(int8_t), S8VECTOR_TYPE)

#define BGL_ALLOC_U8VECTOR(len) \
   alloc_hvector(len, sizeof(uint8_t), U8VECTOR_TYPE)

#define BGL_ALLOC_S16VECTOR(len) \
   alloc_hvector(len, sizeof(int16_t), S16VECTOR_TYPE)

#define BGL_ALLOC_U16VECTOR(len) \
   alloc_hvector(len, sizeof(uint16_t), U16VECTOR_TYPE)

#define BGL_ALLOC_S32VECTOR(len) \
   alloc_hvector(len, sizeof(int32_t), S32VECTOR_TYPE)

#define BGL_ALLOC_U32VECTOR(len) \
   alloc_hvector(len, sizeof(uint32_t), U32VECTOR_TYPE)

#define BGL_ALLOC_S64VECTOR(len) \
   alloc_hvector(len, sizeof(BGL_LONGLONG_T), S64VECTOR_TYPE)

#define BGL_ALLOC_U64VECTOR(len) \
   alloc_hvector(len, sizeof(unsigned BGL_LONGLONG_T), U64VECTOR_TYPE)

#define BGL_ALLOC_F32VECTOR(len) \
   alloc_hvector(len, sizeof(float), F32VECTOR_TYPE)

#define BGL_ALLOC_F64VECTOR(len) \
   alloc_hvector(len, sizeof(double), F64VECTOR_TYPE)

#define BGL_SU8VECTOR_COPY(target, tstart, source, sstart, ssend) \
   memmove((void *)&BGL_S8VREF(target, tstart), (void *)&BGL_S8VREF(source, sstart), \
	   (ssend - sstart))
   
#define BGL_S8VECTOR_COPY(target, tstart, source, sstart, ssend) \
   BGL_SU8VECTOR_COPY(target, tstart, source, sstart, ssend)
   
#define BGL_U8VECTOR_COPY(target, tstart, source, sstart, ssend) \
   BGL_SU8VECTOR_COPY(target, tstart, source, sstart, ssend)
   
#define BGL_SU16VECTOR_COPY(target, tstart, source, sstart, ssend) \
   memmove((void *)&BGL_S16VREF(target, tstart), (void *)&BGL_S16VREF(source, sstart), \
      (ssend - sstart) * 2)
   
#define BGL_S16VECTOR_COPY(target, tstart, source, sstart, ssend) \
   BGL_SU16VECTOR_COPY(target, tstart, source, sstart, ssend)
   
#define BGL_U16VECTOR_COPY(target, tstart, source, sstart, ssend) \
   BGL_SU16VECTOR_COPY(target, tstart, source, sstart, ssend)
   
#define BGL_SU32VECTOR_COPY(target, tstart, source, sstart, ssend) \
   memmove((void *)&BGL_S32VREF(target, tstart), (void *)&BGL_S32VREF(source, sstart), \
      (ssend - sstart) * 4)
   
#define BGL_S32VECTOR_COPY(target, tstart, source, sstart, ssend) \
   BGL_SU32VECTOR_COPY(target, tstart, source, sstart, ssend)
   
#define BGL_U32VECTOR_COPY(target, tstart, source, sstart, ssend) \
   BGL_SU32VECTOR_COPY(target, tstart, source, sstart, ssend)
   
#define BGL_SU64VECTOR_COPY(target, tstart, source, sstart, ssend) \
   memmove((void *)&BGL_S64VREF(target, tstart), (void *)&BGL_S64VREF(source, sstart), \
      (ssend - sstart) * 8)
   
#define BGL_S64VECTOR_COPY(target, tstart, source, sstart, ssend) \
   BGL_SU64VECTOR_COPY(target, tstart, source, sstart, ssend)
   
#define BGL_U64VECTOR_COPY(target, tstart, source, sstart, ssend) \
   BGL_SU64VECTOR_COPY(target, tstart, source, sstart, ssend)
   
#define BGL_F32VECTOR_COPY(target, tstart, source, sstart, ssend) \
   memmove((void *)&BGL_F32VREF(target, tstart), (void *)&BGL_F32VREF(source, sstart), \
      (ssend - sstart) * 4)
   
#define BGL_F64VECTOR_COPY(target, tstart, source, sstart, ssend) \
   memmove((void *)&BGL_F64VREF(target, tstart), (void *)&BGL_F64VREF(source, sstart), \
      (ssend - sstart) * 8)
   
/*---------------------------------------------------------------------*/
/*    Vector stack allocation                                          */
/*---------------------------------------------------------------------*/
#if (BGL_HAVE_ALLOCA && (BGL_TAGGING != BGL_TAGGING_NAN) && defined(__GNUC__))
#  if(!defined(TAG_VECTOR))
#     define BGL_CREATE_STACK_VECTOR(len) \
      ({ \
      obj_t vector; \
      long byte_size = VECTOR_SIZE + ((len-1) * OBJ_SIZE); \
      vector = alloca(byte_size); \
      vector->vector.header = BGL_MAKE_VECTOR_HEADER(vector, VECTOR_TYPE, len); \
      BVECTOR(vector); \
      })
#   else
#     define BGL_CREATE_STACK_VECTOR(len) \
      ({ \
      obj_t vector; \
      long byte_size = VECTOR_SIZE + ((len-1) * OBJ_SIZE); \
      vector = alloca(byte_size); \
      vector->vector.length = len; \
      BVECTOR(vector); \
      })
#   endif
#else
#  define BGL_CREATE_STACK_VECTOR(len) create_vector(len)
#endif   

/*---------------------------------------------------------------------*/
/*    Arrrays                                                          */
/*---------------------------------------------------------------------*/
#if BGL_VECTOR_LENGTH_FIELDP
#  define BGL_ARRAY_LENGTH(a) (BGL_ARRAY(a).length)
#else
#  define BGL_ARRAY(_v) BGL_HEADER_FULLSIZE(COBJECT(_v)->header)
#endif

#define BGL_ARRAY_TYPE_NAME(at) ((obj_t)(BGL_ARRAY_TYPE(at).name))
#define BGL_ARRAY_TYPE_ALLOC(at) ((obj_t)(BGL_ARRAY_TYPE(at).alloc))
#define BGL_ARRAY_TYPE_COPY(at) ((obj_t)(BGL_ARRAY_TYPE(at).copy))
#define BGL_ARRAY_TYPE_FILL(at) ((obj_t)(BGL_ARRAY_TYPE(at).fill))
#define BGL_ARRAY_TYPE_REF(at) ((obj_t)(BGL_ARRAY_TYPE(at).ref))
#define BGL_ARRAY_TYPE_SET(at) ((obj_t)(BGL_ARRAY_TYPE(at).set))

#define BGL_ARRAY_LITERAL_NAME(al) ((obj_t)(BGL_ARRAY_LITERAL(al).name))
#define BGL_ARRAY_LITERAL_VALUE(al) ((obj_t)(BGL_ARRAY_LITERAL(al).value))

#define BGL_ARRAY_ATYPE(arr) \
   ((obj_t)BGL_ARRAY(arr).atype)
#define BGL_ARRAY_ATYPE_SET(arr, at) \
   (BGL_ARRAY(arr).atype = ((struct bgl_array_type *)at), BUNSPEC)

#define BGL_MAKE_ARRAY(type, ftype, atype, len) \
   ((type)bgl_make_array(atype, sizeof(ftype), len))

#define BGL_ARRAY_REF(ty, arr, idx) \
   ((&(((ty)(BGL_CPTR(arr)))->el0))[idx])
#define BGL_ARRAY_SET(ty, arr, idx, val) \
   (BGL_ARRAY_REF(ty, arr, idx) = (val), BUNSPEC)

extern obj_t bgl_make_array(obj_t, int, int);
extern obj_t bgl_make_array_literal(obj_t, obj_t);

/*---------------------------------------------------------------------*/
/*    C++                                                              */
/*---------------------------------------------------------------------*/
#ifdef __cplusplus
}
#endif
#endif

