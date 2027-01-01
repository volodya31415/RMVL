#include "R_ext/Arith.h"
#include <stdio.h>
#include <math.h>
#ifndef __WIN32__
#include <sys/mman.h>
#else
#include <windows.h>
#include <winbase.h>
#include <io.h>
#endif
#include <errno.h>
#include "libMVL.h"

#include <R.h>
#include <Rinternals.h>
#include "R_ext/Rdynload.h"
//#include <Rext/Print.h>

#ifdef __WIN32__
/* Windows ucrt has fseek and ftell use 32-bit values even on 64-bit Windows */
#define fseek _fseeki64
#define ftell _ftelli64
#endif

#define RMVL_NA_integer64  (1LL<<63)

static inline SEXP mkCharU(unsigned char *s)
{
return(mkChar((char *)s));
}

static inline SEXP mkCharLenU(const unsigned char *s, int len)
{
return(mkCharLen((char *)s, len));
}

typedef struct {
	FILE *f;
	LIBMVL_CONTEXT *ctx;
#ifdef __WIN32__
	HANDLE f_handle;
	HANDLE f_map_handle;
#endif
	int modified;
	} MMAPED_LIBRARY;
	
MMAPED_LIBRARY *libraries=NULL;
size_t libraries_size=0;
int libraries_free=0;

SEXP mmap_library(SEXP filename, SEXP mode0)
{
int i, mode;
int idx;
MMAPED_LIBRARY *p;
const char *fn;
SEXP ans;
LIBMVL_OFFSET64 length;
void *data;

if(length(mode0)!=1) {
	error("mmap_library argument mode has to be length 1 integer");
	return(R_NilValue);
	}
	
mode=INTEGER(mode0)[0];
fn=CHAR(asChar(filename));

idx=-1;
for(i=0;i<libraries_free;i++) {
	if(libraries[i].ctx==NULL) {
		idx=i;
		break;
		}
	}

if(idx<0 && (libraries_free>=libraries_size)) {
	size_t new_libraries_size=2*libraries_size+10;
	p=calloc(new_libraries_size, sizeof(*libraries));
	if(p==NULL) {
		error("Opening MVL library \"%s\": out of memory", fn);
		return(R_NilValue);
		}
	libraries_size=new_libraries_size;
	if(libraries_free>0)memcpy(p, libraries, libraries_free*sizeof(*libraries));
	free(libraries);
	libraries=p;
	}
if(idx<0) {
	idx=libraries_free;
	libraries_free++;
	}

//Rprintf("Accessing MVL library from %s\n", fn);

p=&libraries[idx];
memset(p, 0, sizeof(*p));

#ifdef __WIN32__
switch(mode) {
	case 0:
		p->f=fopen(fn, "rb");
		break;
	case 1:
		p->f=fopen(fn, "rb+");
		break;
	case 2: 
		p->f=fopen(fn, "wb");
		break;
	case 3:
		p->f=fopen(fn, "wb+");
		break;
	default:
		error("Unknown mode %d", mode);
		return(R_NilValue);
		
	}
#else 
switch(mode) {
	case 0:
		p->f=fopen(fn, "r");
		break;
	case 1:
		p->f=fopen(fn, "r+");
		break;
	case 2: 
		p->f=fopen(fn, "w");
		break;
	case 3:
		p->f=fopen(fn, "w+");
		break;
	default:
		error("Unknown mode %d", mode);
		return(R_NilValue);
		
	}
#endif
if(p->f==NULL) {
	error("Opening MVL library \"%s\": %s", fn, strerror(errno));
	return(R_NilValue);
	}
	
fseek(p->f, 0, SEEK_END);
length=ftell(p->f);
fseek(p->f, 0, SEEK_SET);

p->ctx=mvl_create_context();
p->ctx->f=p->f;

if(length>0) {
#ifdef __WIN32__
	p->f_handle=(HANDLE)_get_osfhandle(fileno(p->f));
	if(p->f_handle==NULL) {
		fclose(p->f);
		p->f=NULL;
		mvl_free_context(p->ctx);
		p->ctx=NULL;
		error("Cannot obtain Win32 file handle for \"%s\"", fn);
		return(R_NilValue);
		}
	
	p->f_map_handle=CreateFileMappingA(p->f_handle, NULL, PAGE_READONLY, 0, 0, NULL);
	if(p->f_map_handle==NULL) {
		fclose(p->f);
		p->f=NULL;
		mvl_free_context(p->ctx);
		p->ctx=NULL;
		error("Cannot obtain Win32 file mapping object for \"%s\"", fn);
		return(R_NilValue);
		}
		
	data=MapViewOfFile(p->f_map_handle, FILE_MAP_READ, 0, 0, length);
	if(data==NULL) {
		fclose(p->f);
		p->f=NULL;
		mvl_free_context(p->ctx);
		p->ctx=NULL;
		error("Cannot create Win32 File mapping view for \"%s\"", fn);
		return(R_NilValue);
		}

#else
	data=mmap(NULL, length, PROT_READ, MAP_SHARED, fileno(p->f), 0);
	if(data==MAP_FAILED) {
		fclose(p->f);
		p->f=NULL;
		mvl_free_context(p->ctx);
		p->ctx=NULL;
		error("Memory mapping MVL library for \"%s\": %s", fn, strerror(errno));
		return(R_NilValue);
		}
#endif
	mvl_clear_error(p->ctx);
	mvl_load_image(p->ctx, data, length);
	if(mvl_get_error(p->ctx)) {
		fclose(p->f);
		p->f=NULL;
		mvl_free_context(p->ctx);
		p->ctx=NULL;
		error("Loading MVL image for \"%s\": %s", fn, strerror(errno));
		return(R_NilValue);
		}
	fseek(p->f, 0, SEEK_END);
	if(mode==0) {
		/* Read-only mapping; no need to use up a file descriptor */
		fclose(p->f);
		p->f=NULL;
		p->ctx->f=NULL;
		}
	} else {
	mvl_write_preamble(p->ctx);
	p->modified=1;
	}
	
ans=PROTECT(allocVector(INTSXP, 1));
INTEGER(ans)[0]=idx;
UNPROTECT(1);
return(ans);
}

SEXP remap_library(SEXP idx0, SEXP mode0)
{
int mode;
int idx;
int err;
MMAPED_LIBRARY *p;
LIBMVL_OFFSET64 new_length;
size_t cur;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("close_library requires a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0)return(R_NilValue);
if(idx>=libraries_free)return(R_NilValue);

p=&(libraries[idx]);


if(length(mode0)!=1) {
	error("mmap_library argument mode has to be length 1 integer");
	return(R_NilValue);
	}
	
mode=INTEGER(mode0)[0];

if(p->f==NULL) {
	error("Cannot remap read-only library");
	return(R_NilValue);
	}
	
if(mode==0) {
	/* Read-only mapping; no need to use up a file descriptor */
	if(p->modified) {
		p->modified=0;
		mvl_close(p->ctx);
		if(mvl_get_error(p->ctx)!=0)
			error("Error %d encountered when closing MVL file: %s", mvl_get_error(p->ctx), mvl_strerror(p->ctx));
		}			
	}
	
fflush(p->f);
	
cur=ftell(p->f);
fseek(p->f, 0, SEEK_END);
new_length=ftell(p->f);
fseek(p->f, cur, SEEK_SET);

if(new_length>0) {
#ifdef __WIN32__
	p->f_handle=(HANDLE)_get_osfhandle(fileno(p->f));
	if(p->f_handle==NULL) {
		fclose(p->f);
		p->f=NULL;
		error("Cannot obtain Win32 file handle");
		return(R_NilValue);
		}
	
	UnmapViewOfFile(p->ctx->data);
	CloseHandle(p->f_map_handle);
	p->ctx->data_size=new_length;
	
	p->f_map_handle=CreateFileMappingA(p->f_handle, NULL, PAGE_READONLY, 0, 0, NULL);
	if(p->f_map_handle==NULL) {
		fclose(p->f);
		p->f=NULL;
		error("Cannot obtain Win32 file mapping object");
		return(R_NilValue);
		}
		
	p->ctx->data=MapViewOfFile(p->f_map_handle, FILE_MAP_READ, 0, 0, p->ctx->data_size);
	if(p->ctx->data==NULL) {
		fclose(p->f);
		p->f=NULL;
		error("Cannot create Win32 File mapping view");
		return(R_NilValue);
		}

#else
	if(p->ctx->data!=NULL) {
		if(munmap(p->ctx->data, p->ctx->data_size)!=0) {
			error("Unmapping data: %s", strerror(errno));
			}
		}

	p->ctx->data_size=new_length;

	p->ctx->data=mmap(NULL, new_length, PROT_READ, MAP_SHARED, fileno(p->f), 0);
	if(p->ctx->data==MAP_FAILED) {
		p->ctx->data=NULL;
		p->ctx->data_size=0;
		error("Memory mapping MVL library: %s", strerror(errno));
		return(R_NilValue);
		}
#endif
	if(mode==0) {
		/* Read-only mapping; no need to use up a file descriptor */
		fclose(p->f);
		p->f=NULL;
		p->ctx->f=NULL;
		}
	p->ctx->full_checksums_offset=mvl_find_directory_entry(p->ctx, LIBMVL_FULL_CHECKSUMS_DIRECTORY_KEY);
	if((p->ctx->full_checksums_offset!=LIBMVL_NULL_OFFSET) && (err=mvl_validate_vector2(p->ctx, p->ctx->full_checksums_offset))) {
		error("Invalid MVL checksums vector: %d", err);
		p->ctx->full_checksums_offset=LIBMVL_NULL_OFFSET;
		}
	} else {
	p->ctx->full_checksums_offset=LIBMVL_NULL_OFFSET;
	}
	
return(R_NilValue);
}

SEXP close_library(SEXP idx0)
{
int idx; 
MMAPED_LIBRARY *p;
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("close_library requires a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0)return(R_NilValue);
if(idx>=libraries_free)return(R_NilValue);

p=&(libraries[idx]);

if(p->ctx==NULL)return(R_NilValue);

if(p->ctx->data!=NULL) {
#ifndef __WIN32__
	if(munmap(p->ctx->data, p->ctx->data_size)!=0) {
		error("Unmapping data: %s", strerror(errno));
		}
#else
	UnmapViewOfFile(p->ctx->data);
	CloseHandle(p->f_map_handle);
#endif
	p->ctx->data=NULL;
	}
	
if(p->modified) {
	mvl_close(p->ctx);
	if(mvl_get_error(p->ctx)!=0)
		error("Error %d encountered when closing MVL file: %s", mvl_get_error(p->ctx), mvl_strerror(p->ctx));
	}
	
mvl_free_context(p->ctx);
p->ctx=NULL;
if(p->f!=NULL)fclose(p->f);
p->f=NULL;

return(R_NilValue);
}

SEXP compute_full_checksums(SEXP idx0)
{
int idx; 
MMAPED_LIBRARY *p;
LIBMVL_OFFSET64 offset;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("compute_full_checksums requires a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0)return(R_NilValue);
if(idx>=libraries_free)return(R_NilValue);

p=&(libraries[idx]);

if(p->ctx==NULL)return(R_NilValue);

if(p->f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
	
if(MVL_CONTEXT_DATA(p->ctx)==NULL) {
	error("compute_full_checksums requires mapped library");
	return(R_NilValue);
	}
	
offset=mvl_write_hash64_checksum_vector(p->ctx, MVL_CONTEXT_DATA(p->ctx), 0, MVL_CONTEXT_DATA_SIZE(p->ctx), 65536);
if(offset==LIBMVL_NULL_OFFSET) {
	if(mvl_get_error(p->ctx)!=0)
		error("Error %d encountered when writing checksums: %s", mvl_get_error(p->ctx), mvl_strerror(p->ctx));
		else
		error("Null offset while writing checksums");
	return(R_NilValue);
	}
	
mvl_add_directory_entry(p->ctx, offset, LIBMVL_FULL_CHECKSUMS_DIRECTORY_KEY);
p->modified=1;

if(mvl_get_error(p->ctx)!=0)
	error("Error %d encountered when writing checksums: %s", mvl_get_error(p->ctx), mvl_strerror(p->ctx));

return(R_NilValue);
}


SEXP VECTOR_ELT_STR(SEXP list, const char *s)
{
SEXP elt=R_NilValue;
SEXP names=PROTECT(getAttrib(list, R_NamesSymbol));
SEXP sch;

if(xlength(names)<xlength(list)) {
	UNPROTECT(1);
	return(R_NilValue);
	}

for (long i=0; i<xlength(list); i++) {
	sch=STRING_ELT(names, i);
	if(sch==NA_STRING)continue;
	if(!strcmp(CHAR(sch), s)) {
		elt = VECTOR_ELT(list, i);
		break;
		}
	}
UNPROTECT(1);
return elt;
}


void decode_mvl_object(SEXP obj, int *idx, LIBMVL_OFFSET64 *ofs)
{
SEXP sidx, sofs;
double doffset;
LIBMVL_OFFSET64 *offset=(LIBMVL_OFFSET64 *)&doffset;

sidx=PROTECT(VECTOR_ELT_STR(obj, "handle"));
sofs=PROTECT(VECTOR_ELT_STR(obj, "offset"));

*idx=-1;
*ofs=0;

if(sidx!=R_NilValue && length(sidx)==1 && TYPEOF(sidx)==INTSXP)*idx=INTEGER(sidx)[0];

if(*idx>=libraries_free)*idx=-1;
if((*idx)>=0 && libraries[*idx].ctx==NULL)*idx=-1;

if((*idx)>=0 && sofs!=R_NilValue && length(sofs)==1 && TYPEOF(sofs)==REALSXP) {
	doffset=REAL(sofs)[0];
	*ofs=*offset;
	if(*ofs>=libraries[*idx].ctx->data_size) {
		*idx=-1;
		*ofs=0;
		}
	}

UNPROTECT(2);
}


SEXP verify_full_checksums(SEXP idx0)
{
int idx; 
MMAPED_LIBRARY *p;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("verify_full_checksums requires a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0)return(R_NilValue);
if(idx>=libraries_free)return(R_NilValue);

p=&(libraries[idx]);

if(p->ctx==NULL) {
	error("context is null");
	return(R_NilValue);
	}
	
if(MVL_CONTEXT_DATA(p->ctx)==NULL) {
	error("verify_full_checksums requires mapped library");
	return(R_NilValue);
	}

if(p->ctx->full_checksums_offset==LIBMVL_NULL_OFFSET) {
	error("Checksums not found");
	return(R_NilValue);
	}
	
if(mvl_verify_full_checksum_vector(p->ctx, NULL, NULL, 0)) {
	error("Error verifying full checksums: %s", mvl_strerror(p->ctx));
	return(R_NilValue);
	}


return(R_NilValue);
}


SEXP verify_mvl_object_checksums(SEXP obj)
{
int idx; 
MMAPED_LIBRARY *p;
LIBMVL_OFFSET64 ofs;

decode_mvl_object(obj, &idx, &ofs);

if(idx<0 || idx>=libraries_free) {
	error("invalid MVL_OBJECT");
	return(R_NilValue);
	}

p=&(libraries[idx]);

if(p->ctx==NULL) {
	error("context is null");
	return(R_NilValue);
	}
	
if(MVL_CONTEXT_DATA(p->ctx)==NULL) {
	error("verify_full_checksums requires mapped library");
	return(R_NilValue);
	}

if(p->ctx->full_checksums_offset==LIBMVL_NULL_OFFSET) {
	error("Checksums not found");
	return(R_NilValue);
	}
	
if(mvl_verify_checksum_vector2(p->ctx, NULL, NULL, 0, ofs)) {
	error("Error verifying checksums: %s", mvl_strerror(p->ctx));
	return(R_NilValue);
	}


return(R_NilValue);
}


LIBMVL_VECTOR * get_mvl_vector(int idx, LIBMVL_OFFSET64 offset)
{
int err;
if(idx<0 || idx>=libraries_free || offset==0)return(NULL);

if(libraries[idx].ctx==NULL)return(NULL);

if(MVL_CONTEXT_DATA(libraries[idx].ctx)==NULL)return(NULL);

if((err=mvl_validate_vector2(libraries[idx].ctx, offset))<0) {
	error("Invalid vector: error %d", err);
	return(NULL);
	}

return((LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]));
}

LIBMVL_NAMED_LIST * get_mvl_named_list(int idx, LIBMVL_OFFSET64 offset)
{
if(idx<0 || idx>=libraries_free || offset==0)return(NULL);

if(libraries[idx].ctx==NULL)return(NULL);

if(MVL_CONTEXT_DATA(libraries[idx].ctx)==NULL)return(NULL);

return(mvl_read_named_list(libraries[idx].ctx, MVL_CONTEXT_DATA(libraries[idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[idx].ctx), offset));
}

int get_indices(SEXP indices, LIBMVL_VECTOR *vector, LIBMVL_OFFSET64 *N0, LIBMVL_OFFSET64 **v_idx0)
{
LIBMVL_OFFSET64 *v_idx;
LIBMVL_OFFSET64 N, count, data_offset;
int data_idx;
LIBMVL_VECTOR *vec;

double *pd;
int *pi;

*N0=0;
*v_idx0=NULL;

switch(TYPEOF(indices)) {
	case VECSXP:
		decode_mvl_object(indices, &data_idx, &data_offset);
		vec=get_mvl_vector(data_idx, data_offset);
		
		if(vec==NULL) {
			error("Invalid MVL object or R vector passed as indices");
			return(-1);
			}
		N=mvl_vector_length(vec);
		v_idx=calloc(N, sizeof(*v_idx));
		if(v_idx==NULL) {
			error("Not enough memory");
			return(-2);
			}
		
		switch(mvl_vector_type(vec)) {
			case LIBMVL_VECTOR_OFFSET64:
				for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=mvl_vector_data_int64(vec)[m]-1;
//				memcpy(v_idx, mvl_vector_data_offset(vec), N*sizeof(*v_idx));
				break;
			case LIBMVL_VECTOR_INT32:
				for(LIBMVL_OFFSET64 m=0;m<N;m++) {
					int a=mvl_vector_data_int32(vec)[m];
					v_idx[m]=(a==NA_INTEGER || a<1)? ~(LIBMVL_OFFSET64)0 : a-1;
					}
				break;
			case LIBMVL_VECTOR_INT64:
				for(LIBMVL_OFFSET64 m=0;m<N;m++) {
					long long int a=mvl_vector_data_int64(vec)[m];
					v_idx[m]=(a==RMVL_NA_integer64 || a<1)? ~(LIBMVL_OFFSET64)0 : a-1;
					}
				break;
			case LIBMVL_VECTOR_DOUBLE:
				for(LIBMVL_OFFSET64 m=0;m<N;m++) {
					double a=mvl_vector_data_double(vec)[m];
					v_idx[m]=!isfinite(a) || (a<1.0) || (a==NA_REAL) ? ~(LIBMVL_OFFSET64)0 : (LIBMVL_OFFSET64) (a-1.0) ;
					}
				break;
			case LIBMVL_VECTOR_FLOAT:
				for(LIBMVL_OFFSET64 m=0;m<N;m++) {
					float a=mvl_vector_data_float(vec)[m];
					v_idx[m]=!isfinite(a) || (a<1.0) ? ~(LIBMVL_OFFSET64)0 : (LIBMVL_OFFSET64) (a-1.0) ;
					}
				break;
			default:
				free(v_idx);
				error("Cannot interpret MVL object as indices");
				return(-3);
				break;
			}
		break;
	case REALSXP:
		N=xlength(indices);
		v_idx=calloc(N, sizeof(*v_idx));
		if(v_idx==NULL) {
			error("Not enough memory");
			return(-4);
			}
		pd=REAL(indices);
		for(LIBMVL_OFFSET64 m=0;m<N;m++) {
			double a=pd[m];
			v_idx[m]=!isfinite(a) || (a<1.0) || (a==NA_REAL) ? ~(LIBMVL_OFFSET64)0 : (LIBMVL_OFFSET64) (a-1.0) ;
			}
		break;
	case INTSXP:
		N=xlength(indices);
		v_idx=calloc(N, sizeof(*v_idx));
		if(v_idx==NULL) {
			error("Not enough memory");
			return(-5);
			}
		pi=INTEGER(indices);
		for(LIBMVL_OFFSET64 m=0;m<N;m++) {
			int a=pi[m];
			v_idx[m]=(a==NA_INTEGER || a<1)? ~(LIBMVL_OFFSET64)0 : a-1;
			}
		break;
	case LGLSXP:
		N=xlength(indices);
		pi=LOGICAL(indices);
		count=0;
		for(LIBMVL_OFFSET64 m=0;m<N;m++)if(pi[m])count++;
		
		v_idx=calloc(count, sizeof(*v_idx));
		if(v_idx==NULL) {
			error("Not enough memory");
			return(-5);
			}
		for(LIBMVL_OFFSET64 m=0, k=0;m<N;m++)
			if(pi[m] && (pi[m]!=NA_LOGICAL)) {
				v_idx[k]=m;
				k++;
				}
		break;
	case NILSXP:
		if(vector==NULL) {
			error("Cannot infer vector length");
			return(-6);
			}
		N=mvl_vector_length(vector);
		if(mvl_vector_type(vector)==LIBMVL_PACKED_LIST64)N--;
		v_idx=calloc(N, sizeof(*v_idx));
		if(v_idx==NULL) {
			error("Not enough memory");
			return(-7);
			}
		for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=m;
		break;
	default:
		error("Cannot interpret R object as index");
		return(-8);		
	}
*N0=N;
*v_idx0=v_idx;
return(0);
}

SEXP get_status(void)
{
int max_N=11;
int idx=0, idx2, n_open, nunprot=0;
int j;
SEXP names, ans, data;
	
names=PROTECT(allocVector(STRSXP, max_N));
ans=PROTECT(allocVector(VECSXP, max_N));

#define add_status(name, val)   {\
	if(idx<max_N) { \
		SET_VECTOR_ELT(ans, idx, PROTECT(val)); \
		SET_STRING_ELT(names, idx, mkChar(name)); \
		idx++; \
		} else { \
		Rprintf("*** MVL_INTERNAL_ERROR: too many status fields\n"); \
		} \
	}

add_status("size_t_bytes", ScalarInteger(sizeof(size_t)));
add_status("off_t_bytes", ScalarInteger(sizeof(off_t)));
add_status("long_bytes", ScalarInteger(sizeof(long)));
add_status("offset64_bytes", ScalarInteger(sizeof(LIBMVL_OFFSET64)));
add_status("vector_header_bytes", ScalarInteger(sizeof(LIBMVL_VECTOR_HEADER)));

// This confuses Rchk, but doing manually is worse because Rchk does not properly handle macro expansion

n_open=0;
for(j=0;j<libraries_free;j++)
	if(libraries[j].ctx!=NULL)n_open++;
	
add_status("open_libraries", ScalarInteger(n_open));
	
data=PROTECT(allocVector(INTSXP, n_open));
idx2=0;
for(j=0;j<libraries_free;j++)
	if(libraries[j].ctx!=NULL) {
		INTEGER(data)[idx2]=j;
		idx2++;
		}
		
add_status("library_handles", data);
nunprot++;

data=PROTECT(allocVector(INTSXP, n_open));
idx2=0;
for(j=0;j<libraries_free;j++)
	if(libraries[j].ctx!=NULL) {
		INTEGER(data)[idx2]=libraries[j].ctx->flags;
		idx2++;
		}
		
add_status("library_flags", data);
nunprot++;

data=PROTECT(allocVector(LGLSXP, n_open));
idx2=0;
for(j=0;j<libraries_free;j++)
	if(libraries[j].ctx!=NULL) {
		LOGICAL(data)[idx2]=libraries[j].modified;
		idx2++;
		}
		
add_status("library_modified", data);
nunprot++;

data=PROTECT(allocVector(REALSXP, n_open));
idx2=0;
for(j=0;j<libraries_free;j++)
	if(libraries[j].ctx!=NULL) {
		REAL(data)[idx2]=MVL_CONTEXT_DATA_SIZE(libraries[j].ctx);
		idx2++;
		}
		
add_status("library_length", data);
nunprot++;

data=PROTECT(allocVector(LGLSXP, n_open));
idx2=0;
for(j=0;j<libraries_free;j++)
	if(libraries[j].ctx!=NULL) {
		LOGICAL(data)[idx2]=libraries[j].ctx->full_checksums_offset!=LIBMVL_NULL_OFFSET;
		idx2++;
		}
		
add_status("checksums_present", data);
nunprot++;

#undef add_status
if(idx!=max_N) {
	Rprintf("*** RMVL INTERNAL ERROR: idx=%d vs max_N=%d in %s:%d\n",
		idx, max_N, __FILE__, __LINE__);
	}

setAttrib(ans, R_NamesSymbol, names);
UNPROTECT(idx+nunprot+2);
return(ans);
}

SEXP find_directory_entries(SEXP idx0, SEXP tag)
{
int idx;
SEXP ans, class, sch;
const char *tag0;
long i;
LIBMVL_OFFSET64 offset;
double *doffset=(double *)&offset;
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("find_directory_entries first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL){
	error("invalid MVL handle");
	return(R_NilValue);
	}
ans=PROTECT(allocVector(REALSXP, xlength(tag)));
for(i=0;i<xlength(tag);i++) {
	sch=STRING_ELT(tag, i);
	if(sch==NA_STRING) {
		offset=0;
		REAL(ans)[i]=*doffset;
		} else {
		tag0=CHAR(sch);
		offset=mvl_find_directory_entry(libraries[idx].ctx, tag0);
		REAL(ans)[i]=*doffset;
		}
	}

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);
return(ans);
}

SEXP get_directory(SEXP idx0)
{
int idx;
SEXP ans, class, names;
long i;
LIBMVL_OFFSET64 offset;
double *doffset=(double *)&offset;
LIBMVL_NAMED_LIST *dir;

double *dp;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("get_directory first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL){
	error("invalid MVL handle");
	return(R_NilValue);
	}
dir=libraries[idx].ctx->directory;
ans=PROTECT(allocVector(REALSXP, dir->free));
names=PROTECT(allocVector(STRSXP, dir->free));
dp=REAL(ans);
for(i=0;i<dir->free;i++) {
	SET_STRING_ELT(names, i, mkCharLenU(dir->tag[i], dir->tag_length[i]));
	offset=dir->offset[i];
	dp[i]=*doffset;
	}
setAttrib(ans, R_NamesSymbol, names);
class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(3);
return(ans);
}

SEXP read_lengths(SEXP idx0, SEXP offsets)
{
int idx;
SEXP ans;
long i;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
LIBMVL_VECTOR *vec;
double *d_ans, *d_offsets;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("read_lengths first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
ans=PROTECT(allocVector(REALSXP, xlength(offsets)));
d_ans=REAL(ans);
d_offsets=REAL(offsets);
for(i=0;i<xlength(offsets);i++) {
	doffset=d_offsets[i];
	offset=*offset0;
	if(mvl_validate_vector2(libraries[idx].ctx, offset)) {
		d_ans[i]=NA_REAL;
		continue;
		}
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);
	switch(mvl_vector_type(vec)) {
		case LIBMVL_PACKED_LIST64:
			d_ans[i]=mvl_vector_length(vec)-1;
			break;
		default:
			d_ans[i]=mvl_vector_length(vec);
			break;
		}
	}

UNPROTECT(1);
return(ans);
}

SEXP read_storage_size(SEXP idx0, SEXP offsets)
{
int idx;
SEXP ans;
long i;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
LIBMVL_VECTOR *vec;
double *d_ans, *d_offsets;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("read_storage_size first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
ans=PROTECT(allocVector(REALSXP, xlength(offsets)));
d_ans=REAL(ans);
d_offsets=REAL(offsets);
for(i=0;i<xlength(offsets);i++) {
	doffset=d_offsets[i];
	offset=*offset0;
	int err;
	if((err=mvl_validate_vector2(libraries[idx].ctx, offset))) {
		warning("Invalid vector %d", err);
		d_ans[i]=NA_REAL;
		continue;
		}
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);
	// TODO: it might be better to move this code into libMVL and recurse over metadata
	// However this could be problematic because of interpretation of LIBMVL_OFFSET vectors
	// as incorrectly formed vectors could lead to infinite recursion
	// For now just return the storage size of data of the vector, not any objects it may be pointing to
	d_ans[i]=sizeof(LIBMVL_VECTOR_HEADER);
	switch(mvl_vector_type(vec)) {
		case LIBMVL_VECTOR_CSTRING:
		case LIBMVL_VECTOR_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
			d_ans[i]+=mvl_vector_length(vec);
			break;
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
			d_ans[i]+=mvl_vector_length(vec)*2.0;
			break;
		case LIBMVL_VECTOR_ENUM_STRING_UINT32:
		case LIBMVL_VECTOR_INT32:
		case LIBMVL_VECTOR_FLOAT:
			d_ans[i]+=mvl_vector_length(vec)*4.0;
			break;
		case LIBMVL_VECTOR_INT64:
		case LIBMVL_VECTOR_DOUBLE:
		case LIBMVL_VECTOR_OFFSET64:
		case LIBMVL_VECTOR_CHECKSUM:
			d_ans[i]+=mvl_vector_length(vec)*8.0;
			break;
		case LIBMVL_PACKED_LIST64:
			d_ans[i]+=mvl_vector_length(vec)*8.0+(mvl_vector_data_offset(vec)[mvl_vector_length(vec)-1]-mvl_vector_data_offset(vec)[0]+sizeof(LIBMVL_VECTOR_HEADER));
			break;
		default:
			d_ans[i]=NA_REAL;
			break;
		}

	switch(mvl_vector_type(vec)) {
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
		case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
			LIBMVL_OFFSET64 levels_offset=mvl_vector_enum_levels(vec);
		
			LIBMVL_VECTOR * levels=(LIBMVL_VECTOR *)((unsigned char *)MVL_CONTEXT_DATA(libraries[idx].ctx)+levels_offset);
			d_ans[i]+=mvl_vector_length(levels)*8.0+(mvl_vector_data_offset(levels)[mvl_vector_length(levels)-1]-mvl_vector_data_offset(levels)[0]+sizeof(LIBMVL_VECTOR_HEADER));
			break;
			}
		default:
			break;
		}
	}

UNPROTECT(1);
return(ans);
}

SEXP compute_vector_stats(SEXP idx0, SEXP offsets)
{
int idx;
SEXP ans;
long i, j;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
LIBMVL_VECTOR *vec;
double *d_ans, *d_offsets;
LIBMVL_VEC_STATS stats;
int nfields=sizeof(stats)/sizeof(double);

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("find_directory_entry first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
ans=PROTECT(allocVector(REALSXP, xlength(offsets)*nfields));
d_ans=REAL(ans);
d_offsets=REAL(offsets);
for(i=0;i<xlength(offsets);i++) {
	doffset=d_offsets[i];
	offset=*offset0;
	if(mvl_validate_vector2(libraries[idx].ctx, offset)) {		
		for(j=0;j<nfields;j++)
			d_ans[i*nfields+j]=NA_REAL;
		continue;
		}
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);
	mvl_compute_vec_stats(vec, &stats);
	memcpy(&(d_ans[i*nfields]), &stats, sizeof(stats));
	}

UNPROTECT(1);
return(ans);
}


SEXP read_types(SEXP idx0, SEXP offsets)
{
int idx;
SEXP ans;
long i;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
LIBMVL_VECTOR *vec;

int *p_ans;
double *p_offsets;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("find_directory_entry first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
ans=PROTECT(allocVector(INTSXP, xlength(offsets)));
p_ans=INTEGER(ans);
p_offsets=REAL(offsets);
for(i=0;i<xlength(offsets);i++) {
	doffset=p_offsets[i];
	offset=*offset0;
	if(mvl_validate_vector2(libraries[idx].ctx, offset)) {		
		p_ans[i]=NA_INTEGER;
		continue;
		}
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);
	p_ans[i]=mvl_vector_type(vec);
	}

UNPROTECT(1);
return(ans);
}

/* Prefer raw vectors for types with no exact R equivalent */
SEXP read_vectors_raw(SEXP idx0, SEXP offsets)
{
int idx;
SEXP ans, v, class;
long i, j;
long field_size;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
double *doffset2=(double *)&offset;
LIBMVL_VECTOR *vec;

double *pd;
int *pi;
unsigned char *pc;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("find_directory_entry first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
ans=PROTECT(allocVector(VECSXP, xlength(offsets)));
for(i=0;i<xlength(offsets);i++) {
	doffset=REAL(offsets)[i];
	offset=*offset0;
	if(offset==0 || offset>MVL_CONTEXT_DATA_SIZE(libraries[idx].ctx)-sizeof(LIBMVL_VECTOR_HEADER)) {
		SET_VECTOR_ELT(ans, i, R_NilValue);
		continue;
		}
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);
	switch(mvl_vector_type(vec)) {
		case LIBMVL_VECTOR_UINT8:
		case LIBMVL_VECTOR_CSTRING:
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
				field_size=1;
				break;
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
				field_size=2;
				break;
		case LIBMVL_VECTOR_FLOAT:
		case LIBMVL_VECTOR_INT32:
		case LIBMVL_VECTOR_ENUM_STRING_UINT32:
				field_size=4;
				break;
		case LIBMVL_VECTOR_DOUBLE:
		case LIBMVL_VECTOR_INT64:
		case LIBMVL_VECTOR_OFFSET64:
				field_size=8;
				break;
		default:
			field_size=1;
		}
	switch(mvl_vector_type(vec)) {
		case LIBMVL_VECTOR_UINT8:
		case LIBMVL_VECTOR_INT64:
		case LIBMVL_VECTOR_FLOAT:
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
		case LIBMVL_VECTOR_ENUM_STRING_UINT32:
			v=PROTECT(allocVector(RAWSXP, mvl_vector_length(vec)*field_size));
			pc=RAW(v);
			for(j=0;j<mvl_vector_length(vec)*field_size;j++)
				pc[j]=mvl_vector_data_uint8(vec)[j];
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_CSTRING:
			v=PROTECT(allocVector(STRSXP, 1));
			/* TODO: check that vector length is within R limits */
			if(mvl_string_is_na((char *)mvl_vector_data_uint8(vec), mvl_vector_length(vec)))
				SET_STRING_ELT(v, 0, NA_STRING);
				else
				SET_STRING_ELT(v, 0, mkCharLenU(mvl_vector_data_uint8(vec), mvl_vector_length(vec)));
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			//SET_VECTOR_ELT(ans, i, mkCharLenU(mvl_vector_data_uint8(v), mvl_vector_length(vec)));
			break;
		case LIBMVL_VECTOR_INT32:
			v=PROTECT(allocVector(INTSXP, mvl_vector_length(vec)));
			pi=INTEGER(v);
			for(j=0;j<mvl_vector_length(vec);j++)
				pi[j]=mvl_vector_data_int32(vec)[j];
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_DOUBLE:
			v=PROTECT(allocVector(REALSXP, mvl_vector_length(vec)));
			pd=REAL(v);
			for(j=0;j<mvl_vector_length(vec);j++)
				pd[j]=mvl_vector_data_double(vec)[j];
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_OFFSET64:
			v=PROTECT(allocVector(REALSXP, mvl_vector_length(vec)));
			pd=REAL(v);
			for(j=0;j<mvl_vector_length(vec);j++) {
				offset=mvl_vector_data_offset(vec)[j];
				pd[j]=*doffset2;
				}
			class=PROTECT(allocVector(STRSXP, 1));
			SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
			classgets(v, class);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(2);
			break;
		case LIBMVL_PACKED_LIST64:
			v=PROTECT(allocVector(STRSXP, mvl_vector_length(vec)-1));
			/* TODO: check that vector length is within R limits */
			for(j=0;j<mvl_vector_length(vec)-1;j++) {
				if(mvl_packed_list_is_na(vec, MVL_CONTEXT_DATA(libraries[idx].ctx), j))
					SET_STRING_ELT(v, j, NA_STRING);
					else
					SET_STRING_ELT(v, j, mkCharLenU(mvl_packed_list_get_entry(vec, MVL_CONTEXT_DATA(libraries[idx].ctx), j), mvl_packed_list_get_entry_bytelength(vec, j)));
				}
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		default:
			warning("Unsupported vector type");
			SET_VECTOR_ELT(ans, i, R_NilValue);
			break;
		}
		
	}

UNPROTECT(1);
return(ans);
}

SEXP read_vectors_idx_raw2(SEXP idx0, SEXP offsets, SEXP indicies)
{
int idx;
SEXP ans, v, class;
long i, j, field_size;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
double *doffset2=(double *)&offset;
LIBMVL_VECTOR *vec;
LIBMVL_OFFSET64 *v_idx, N, m, k;

double *pd;
int *pi;
unsigned char *pc;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("read_vectors_idx_raw2 first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
	
if(get_indices(indicies, NULL, &N, &v_idx)!=0) {
	return(R_NilValue);
	}
	
ans=PROTECT(allocVector(VECSXP, xlength(offsets)));
for(i=0;i<xlength(offsets);i++) {
	doffset=REAL(offsets)[i];
	offset=*offset0;
	if(offset==0 || offset>MVL_CONTEXT_DATA_SIZE(libraries[idx].ctx)-sizeof(LIBMVL_VECTOR_HEADER)) {
		SET_VECTOR_ELT(ans, i, R_NilValue);
		continue;
		}
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);

	m=mvl_vector_length(vec);
	for(j=0;j<N;j++) {
		k=v_idx[j];
		if((k<0) || (k>=m)) {
			UNPROTECT(1);
			free(v_idx);
			error("Index is out of range");
			return(R_NilValue);
			}
		}
	
	field_size=mvl_element_size(mvl_vector_type(vec));
	
	/* Unknown type */
	if(field_size<1) {
		SET_VECTOR_ELT(ans, i, R_NilValue);
		continue;
		}

	switch(mvl_vector_type(vec)) {
		case LIBMVL_VECTOR_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
			v=PROTECT(allocVector(RAWSXP, N));
			pc=RAW(v);
			for(j=0;j<N;j++)
				pc[j]=mvl_vector_data_uint8(vec)[v_idx[j]];
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			//SET_VECTOR_ELT(ans, i, mkCharLenU(mvl_vector_data_uint8(v), mvl_vector_length(vec)));
			break;
		case LIBMVL_VECTOR_CSTRING:
			free(v_idx);
			error("String subset not supported");
			return(R_NilValue);
			v=PROTECT(allocVector(STRSXP, 1));
			/* TODO: check that vector length is within R limits */
			SET_STRING_ELT(v, 0, mkCharLenU(mvl_vector_data_uint8(vec), mvl_vector_length(vec)));
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			//SET_VECTOR_ELT(ans, i, mkCharLenU(mvl_vector_data_uint8(v), mvl_vector_length(vec)));
			break;
		case LIBMVL_VECTOR_INT32:
			v=PROTECT(allocVector(INTSXP, N));
			pi=INTEGER(v);
			for(j=0;j<N;j++)
				pi[j]=mvl_vector_data_int32(vec)[v_idx[j]];
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_INT64:
			v=PROTECT(allocVector(RAWSXP, N*field_size));
			pc=RAW(v);
			for(j=0;j<N;j++)
				memcpy(&(pc[j*field_size]), &(mvl_vector_data_int64(vec)[v_idx[j]]), field_size);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);			
			break;
		case LIBMVL_VECTOR_FLOAT:
			v=PROTECT(allocVector(RAWSXP, N*field_size));
			pc=RAW(v);
			for(j=0;j<N;j++)
				memcpy(&(pc[j*field_size]), &(mvl_vector_data_float(vec)[v_idx[j]]), field_size);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);			
			break;
		case LIBMVL_VECTOR_DOUBLE:
			v=PROTECT(allocVector(REALSXP, N));
			pd=REAL(v);
			for(j=0;j<N;j++)
				pd[j]=mvl_vector_data_double(vec)[v_idx[j]];
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_OFFSET64:
			v=PROTECT(allocVector(REALSXP, N));
			pd=REAL(v);
			for(j=0;j<N;j++) {
				offset=mvl_vector_data_offset(vec)[v_idx[j]];
				pd[j]=*doffset2;
				}
			class=PROTECT(allocVector(STRSXP, 1));
			SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
			classgets(v, class);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(2);
			break;
		case LIBMVL_PACKED_LIST64:
			v=PROTECT(allocVector(STRSXP, N));
			/* TODO: check that vector length is within R limits */
			for(j=0;j<N;j++) {
				if(mvl_packed_list_is_na(vec, MVL_CONTEXT_DATA(libraries[idx].ctx), v_idx[j]))
					SET_STRING_ELT(v, j, NA_STRING);
					else
					SET_STRING_ELT(v, j, mkCharLenU(mvl_packed_list_get_entry(vec, MVL_CONTEXT_DATA(libraries[idx].ctx), v_idx[j]), mvl_packed_list_get_entry_bytelength(vec, v_idx[j])));
				}
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		default:
			warning("Unsupported vector type");
			SET_VECTOR_ELT(ans, i, R_NilValue);
			break;
		}
	}

UNPROTECT(1);
free(v_idx);
return(ans);
}


SEXP get_vector_data_ptr(SEXP idx0, SEXP offsets)
{
int idx;
SEXP ans;
long i;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
double *doffset2=(double *)&offset;
LIBMVL_VECTOR *vec;

double *p_offsets, *p_ans;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("read_vectors_idx_raw2 first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
ans=PROTECT(allocVector(REALSXP, xlength(offsets)));
p_ans=REAL(ans);
p_offsets=REAL(offsets);
for(i=0;i<xlength(offsets);i++) {
	doffset=p_offsets[i];
	offset=*offset0;
	if(mvl_validate_vector2(libraries[idx].ctx, offset)) {
		UNPROTECT(1);
		error("Invalid vector offset provided");
		return(R_NilValue);
		}
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);
	
	offset=(LIBMVL_OFFSET64)&(mvl_vector_data(vec));
	p_ans[i]=*doffset2;	
	}
UNPROTECT(1);
return(ans);
}

static inline LIBMVL_OFFSET64 indexR2c(LIBMVL_OFFSET64 idx, LIBMVL_OFFSET64 idx_default)
{
return(idx<1 ? idx_default : idx-1);
}

#define RV_SUFFIX _int64
#define RV_INTEGER64
#include "read_vectors.h"

#undef RV_SUFFIX
#undef RV_INTEGER64
#include "read_vectors.h"


SEXP read_metadata(SEXP idx0, SEXP offsets)
{
int idx;
SEXP ans, class;
long i;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
double *doffset2=(double *)&offset;
LIBMVL_VECTOR *vec;
double *dans;
int err;
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("read_metadata first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
ans=PROTECT(allocVector(REALSXP, xlength(offsets)));
dans=REAL(ans);
for(i=0;i<xlength(offsets);i++) {
	doffset=REAL(offsets)[i];
	offset=*offset0;
	if((err=mvl_validate_vector2(libraries[idx].ctx, offset))) {
		Rprintf("offset=%lld data=%p length=%lld err=%d\n", offset, MVL_CONTEXT_DATA(libraries[idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[idx].ctx), err);
		offset=0;
		dans[i]=NA_REAL;
		continue;
		} 
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);
	offset=mvl_vector_metadata_offset(vec);
	dans[i]=*doffset2;
	}

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);
return(ans);
}

SEXP add_directory_entries(SEXP idx0, SEXP tags, SEXP offsets)
{
long i;
int idx;
double doffset;
SEXP sch;
LIBMVL_OFFSET64 *offset=(LIBMVL_OFFSET64 *)&doffset;
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("add_directory_entries first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(xlength(tags)!=xlength(offsets)) {
	error("add_directory_entries requires number of tags to match number of offsets");
	return(R_NilValue);
	}
for(i=0;i<xlength(tags);i++) {
	doffset=REAL(offsets)[i];
	sch=STRING_ELT(tags, i);
	if(sch==NA_STRING)
		warning("Ignoring attempt to add directory entry with NA (missing value) tag");
		else
		mvl_add_directory_entry(libraries[idx].ctx, *offset, CHAR(sch));
	}
return(R_NilValue);
}

LIBMVL_NAMED_LIST * is_enum_vector_optimal(LIBMVL_OFFSET64 count_data, SEXP *data, LIBMVL_OFFSET64 count_vec, LIBMVL_VECTOR **vec, int *library_idx)
{
LIBMVL_OFFSET64 N_data=0, N_packed=0, N_enum=0, N_enum32=0, N;

for(LIBMVL_OFFSET64 i=0;i<count_data;i++)N_data+=xlength(data[i]);

for(LIBMVL_OFFSET64 i=0;i<count_data;i++)
	if(TYPEOF(data[i])!=STRSXP)return(NULL);

for(LIBMVL_OFFSET64 i=0;i<count_vec;i++)
	switch(mvl_vector_type(vec[i])) {
		case LIBMVL_PACKED_LIST64:
			N_packed+=mvl_vector_nentries(vec[i]);
			break;
		case LIBMVL_VECTOR_ENUM_STRING_UINT2:
		case LIBMVL_VECTOR_ENUM_STRING_UINT4:
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
			N_enum+=mvl_vector_length(vec[i]);
			break;			
		case LIBMVL_VECTOR_ENUM_STRING_UINT32:
			N_enum32+=mvl_vector_length(vec[i]);
			break;
		default: /* UNKNOWN type */
			return(NULL);
		}

N=N_data+N_packed+N_enum+N_enum32;

LIBMVL_OFFSET64 N_max_levels=N>>8;

if(N_max_levels<1)return(NULL);

/* We are adding a small amount of strings to mostly enum vector */
//if(N_data+N_packed<1)return(1);
//if(((N_data+N_packed)< ((N_enum+(N_enum32>>2))>>6)) && ((N_data+N_packed)< (1LLU<<30)))return(1);

/* N_packed has too many levels already */
if(N_packed>=(1LLU<<32))return(NULL);

/* N_packed is most of the data */
if((N_packed>1024) && N_packed>((N_data+N_enum)>>4))return(NULL);
if(N_packed>((N_data+N_enum+N_enum32)))return(NULL);

/* Larger savings margin */
LIBMVL_OFFSET64 N2_max_levels=N>>10;

LIBMVL_NAMED_LIST *cache=mvl_create_named_list(100);

if(cache==NULL) {
	error("Out of memory");
	return(NULL);
	}
mvl_recompute_named_list_hash(cache);

/* Compute levels */
for(LIBMVL_OFFSET64 j=0;j<count_data;j++) {
for(LIBMVL_OFFSET64 i=0;i<xlength(data[j]);i++) {
	SEXP sch=STRING_ELT(data[j], i);
	const char *ch;
	long long len;
	if(sch==NA_STRING) {
		continue;
		} else {
		ch=CHAR(sch);
		len=xlength(sch);
		}
	if(mvl_find_list_entry(cache, len, ch))continue;
	mvl_add_list_entry(cache, len, ch, 1);
	if(cache->free>N_max_levels) {
		mvl_free_named_list(cache);
		return(NULL);
		} else
	/* Avoid using UINT32 enums unless the savings are large */
	if(cache->free>=(1<<16) && (cache->free>N2_max_levels)) {
		mvl_free_named_list(cache);
		return(NULL);
		} else
	/* The largest enum string is UINT32 */
	if(cache->free>=(1LLU<<32)) {
		mvl_free_named_list(cache);
		return(NULL);
		}
	}
}

for(LIBMVL_OFFSET64 j=0;j<count_vec;j++) {
	LIBMVL_VECTOR *v=vec[j];
	switch(mvl_vector_type(v)) {
		case LIBMVL_PACKED_LIST64: {
			void *ctxdata=MVL_CONTEXT_DATA(libraries[library_idx[j]].ctx);
			LIBMVL_OFFSET64 ctxdatasize=MVL_CONTEXT_DATA_SIZE(libraries[library_idx[j]].ctx);
			LIBMVL_OFFSET64 NN=mvl_vector_nentries(v);
			for(LIBMVL_OFFSET64 i=0;i<NN;i++) {
				if(mvl_packed_list_validate_entry(v, ctxdata, ctxdatasize, i)) {
					mvl_free_named_list(cache);
					error("Invalid packed list entry (%lld %lld)", j, i);
					return(NULL);					
					}
				LIBMVL_OFFSET64 len=mvl_packed_list_get_entry_bytelength(v, i);
				const char *ch=(char *)mvl_packed_list_get_entry(v, ctxdata, i);
				if(mvl_find_list_entry(cache, len, ch))continue;
				mvl_add_list_entry(cache, len, ch, 1);
				if(cache->free>N_max_levels) {
					mvl_free_named_list(cache);
					return(NULL);
					} else
				/* Avoid using UINT32 enums unless the savings are large
				 * The issue here is that the levels are sorted lexicographically
				 * and trying to retrieve data in sequential order of UIN32 enum vector
				 *  is likely to produce a lot of random memory accesses to different pages for UINT32
				 */
				if(cache->free>=(1<<16) && (cache->free>N2_max_levels)) {
					mvl_free_named_list(cache);
					return(NULL);
					} else
				/* The largest enum string is UINT32 */
				if(cache->free>=(1LLU<<32)) {
					mvl_free_named_list(cache);
					return(NULL);
					}
				}
			break;
			}
		case LIBMVL_VECTOR_ENUM_STRING_UINT2:
		case LIBMVL_VECTOR_ENUM_STRING_UINT4:
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
		case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
			void *ctxdata=MVL_CONTEXT_DATA(libraries[library_idx[j]].ctx);
			LIBMVL_OFFSET64 levels_offset=mvl_vector_enum_levels(v);
		
			LIBMVL_VECTOR * levels=(LIBMVL_VECTOR *)((unsigned char *)MVL_CONTEXT_DATA(libraries[library_idx[j]].ctx)+levels_offset);
			LIBMVL_OFFSET64 nlevels=mvl_vector_nentries(levels);
			
			for(LIBMVL_OFFSET64 i=0;i<nlevels;i++) {
				LIBMVL_OFFSET64 len=mvl_packed_list_get_entry_bytelength(levels, i);
				const char *ch=(char *)mvl_packed_list_get_entry(levels, ctxdata, i);
				if(mvl_find_list_entry(cache, len, ch))continue;
				mvl_add_list_entry(cache, len, ch, 1);
				if(cache->free>N_max_levels) {
					mvl_free_named_list(cache);
					return(NULL);
					} else
				/* Avoid using UINT32 enums unless the savings are large */
				if(cache->free>=(1<<16) && (cache->free>N2_max_levels)) {
					mvl_free_named_list(cache);
					return(NULL);
					} else
				/* The largest enum string is UINT32 */
				if(cache->free>=(1LLU<<32)) {
					mvl_free_named_list(cache);
					return(NULL);
					}
				}
			break;
			}
		default:
			mvl_free_named_list(cache);
			return(NULL);
			break;
	}
}

return(cache);
}

SEXP mvl_is_enum_vector_optimal(SEXP data)
{
LIBMVL_NAMED_LIST * cache=is_enum_vector_optimal(1, &data, 0, NULL, NULL);
SEXP ans;
ans=PROTECT(allocVector(LGLSXP, 1));
LOGICAL(ans)[0]=(cache==NULL ? 0 : 1);
if(cache!=NULL)mvl_free_named_list(cache);
UNPROTECT(1);
return(ans);
}

SEXP write_vector(SEXP idx0, SEXP type0, SEXP data, SEXP metadata_offset)
{
LIBMVL_OFFSET64 i;
int idx, type;
double dmoffset;
LIBMVL_OFFSET64 *moffset=(LIBMVL_OFFSET64 *)&dmoffset;

LIBMVL_OFFSET64 offset;
double *doffset=(double *)&offset;
const char *ch, **strvec2;
LIBMVL_OFFSET64 *strvec;
long long *idata;
long *strlen2;
float *fdata;
unsigned char *bdata;

double *pd;
int *pi;

SEXP ans, class;
LIBMVL_NAMED_LIST *cache=NULL;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("write_vector first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}

if(length(type0)<1) {
	type=-1;
	} else {
	if(length(type0)!=1 || TYPEOF(type0)!=INTSXP) {
		error("write_vector second argument must be a single integer or NULL");
		return(R_NilValue);
		}
	type=INTEGER(type0)[0];
	if(type>=LIBMVL_VECTOR_ENUM_STRING_UINT2 && type<=LIBMVL_VECTOR_ENUM_STRING_UINT32)
		type=10004;
	}

offset=LIBMVL_NULL_OFFSET;

/* Determine type automatically and check compatibility */
switch(TYPEOF(data)) {
	case STRSXP:
		if(type<0)
			type=10004;
			else 
		if(!(type==10004 
			|| type==10000 
			|| type==10001 
			|| type==LIBMVL_VECTOR_UINT8
			|| (type>=LIBMVL_VECTOR_ENUM_STRING_UINT2 && type<=LIBMVL_VECTOR_ENUM_STRING_UINT32))) {
			error("STRSXP is not compatible with type %d", type);
			return(R_NilValue);
			}
		break;
	case INTSXP:
		if(type<0)
			type=LIBMVL_VECTOR_INT32;
			else
		if(!(type==LIBMVL_VECTOR_INT32
			|| type==LIBMVL_VECTOR_INT64
			|| type==LIBMVL_VECTOR_UINT8
			|| type==LIBMVL_VECTOR_DOUBLE
			)) {
			error("INTSXP is not compatible with type %d", type);
			return(R_NilValue);					
			}
		break;
	case REALSXP:
		if(type<0) {
			if(Rf_inherits(data, "MVL_OFFSET"))type=LIBMVL_VECTOR_OFFSET64;
				else
			if(Rf_inherits(data, "integer64"))type=10002;
				else
				type=LIBMVL_VECTOR_DOUBLE;
			} else
		if(!(type==LIBMVL_VECTOR_INT64
			|| type==LIBMVL_VECTOR_UINT8
			|| type==LIBMVL_VECTOR_FLOAT
			|| type==LIBMVL_VECTOR_DOUBLE
			|| type==10002
			|| type==LIBMVL_VECTOR_OFFSET64
			)) {
			error("REALSXP is not compatible with type %d", type);
			return(R_NilValue);					
			}
		break;
	case LGLSXP:
		if(type<0)
			type=LIBMVL_VECTOR_UINT8;
			else
		if(!(type==LIBMVL_VECTOR_UINT8)) {
			error("LGLSXP is not compatible with type %d", type);
			return(R_NilValue);					
			}
		break;
	case RAWSXP:
		if(type<0)
			type=LIBMVL_VECTOR_UINT8;
			else
		if(!(type==LIBMVL_VECTOR_INT64 || 
			type==LIBMVL_VECTOR_UINT8
			)) {
			error("RAWSXP is not compatible with type %d", type);
			return(R_NilValue);					
			}
		break;
	case VECSXP: {
		int data_idx;
		LIBMVL_OFFSET64 data_offset;
		decode_mvl_object(data, &data_idx, &data_offset);
		LIBMVL_VECTOR *vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			if(!Rf_inherits(data, "MVL_OBJECT"))
				error("Cannot write ordinary lists");
				else
				error("Invalid MVL_OBJECT");
			return(R_NilValue);			
			}

		if(type<0) {
			type=mvl_vector_type(vec);
			switch(type) {
				case LIBMVL_PACKED_LIST64:
				case LIBMVL_VECTOR_ENUM_STRING_UINT2:
				case LIBMVL_VECTOR_ENUM_STRING_UINT4:
				case LIBMVL_VECTOR_ENUM_STRING_UINT8:
				case LIBMVL_VECTOR_ENUM_STRING_UINT16:
				case LIBMVL_VECTOR_ENUM_STRING_UINT32:
					type=10004;
					break;
				default:
					break;
				}
			} else
		if(type!=mvl_vector_type(vec)) {
		switch(mvl_vector_type(vec)) {
			case LIBMVL_VECTOR_UINT8:
				error("MVLVECTOR of type %d is not compatible with type %d", mvl_vector_type(vec), type);
				return(R_NilValue);					
				break;
			case LIBMVL_VECTOR_INT32:
				if(!(type==LIBMVL_VECTOR_DOUBLE || type==LIBMVL_VECTOR_INT64)) {
					error("MVLVECTOR of type %d is not compatible with type %d", mvl_vector_type(vec), type);
					return(R_NilValue);					
					}
				break;
			case LIBMVL_VECTOR_FLOAT:
				if(!(type==LIBMVL_VECTOR_DOUBLE)) {
					error("MVLVECTOR of type %d is not compatible with type %d", mvl_vector_type(vec), type);
					return(R_NilValue);					
					}
				break;
			case LIBMVL_PACKED_LIST64:
			case LIBMVL_VECTOR_ENUM_STRING_UINT2:
			case LIBMVL_VECTOR_ENUM_STRING_UINT4:
			case LIBMVL_VECTOR_ENUM_STRING_UINT8:
			case LIBMVL_VECTOR_ENUM_STRING_UINT16:
			case LIBMVL_VECTOR_ENUM_STRING_UINT32:
				if(!(type==10000 || type==10004 || type==LIBMVL_PACKED_LIST64 ||
					(type>=LIBMVL_VECTOR_ENUM_STRING_UINT2 && type<=LIBMVL_VECTOR_ENUM_STRING_UINT32))) {
					error("MVLVECTOR of type %d is not compatible with type %d", mvl_vector_type(vec), type);
					return(R_NilValue);					
					}
				break;
			default:
				error("MVLVECTOR of type %d is not compatible with type %d", mvl_vector_type(vec), type);
				return(R_NilValue);					
				break;
			}
		}

		break;
		}
	default: 
		error("Unrecognized type=%d ", TYPEOF(data));
		return(R_NilValue);				
		
	}

if(type==10004) {
	cache=is_enum_vector_optimal(1, &data, 0, NULL, NULL);

	if(cache==NULL)type=10000;
		else mvl_sort_named_list(cache);	
	}


libraries[idx].modified=1;

if(length(metadata_offset)<1) {
	*moffset=0;
	} else {
	if(length(metadata_offset)!=1 || TYPEOF(metadata_offset)!=REALSXP) {
		if(cache!=NULL)mvl_free_named_list(cache);
		error("Invalid metadata offset");
		}
	dmoffset=REAL(metadata_offset)[0];
	}

switch(type) {
	case LIBMVL_VECTOR_UINT8:
		switch(TYPEOF(data)) {
			case RAWSXP:
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, xlength(data), RAW(data), *moffset);
				break;
			case LGLSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				int *ld=LOGICAL(data);
				for(i=0;i<xlength(data);i++) {
					bdata[i]=ld[i]==NA_LOGICAL ? 255 : ld[i];
					}
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, xlength(data), bdata, *moffset);
				free(bdata);
				break;
			case INTSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				int *id=INTEGER(data);
				for(i=0;i<xlength(data);i++) {
					if(id[i]==NA_INTEGER)
						bdata[i]=255;
						else
						bdata[i]=id[i] & 0xff;
					}
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, xlength(data), bdata, *moffset);
				free(bdata);
				break;
			case REALSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				double *fd=REAL(data);
				for(i=0;i<xlength(data);i++) {
					if(fd[i]==NA_REAL || !isfinite(fd[i]))
						bdata[i]=255;
						else
						bdata[i]=fd[i];
					}
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, xlength(data), bdata, *moffset);
				free(bdata);
				break;
			case STRSXP:
				if(xlength(data)!=1) {
					if(cache!=NULL)mvl_free_named_list(cache);
					error("Can only convert a single string to UINT8");
					return(R_NilValue);
					}
				SEXP sch=STRING_ELT(data, 0);
				if(sch==NA_STRING) {
					if(*moffset==0)
						offset=mvl_write_cached_string(libraries[idx].ctx, MVL_NA_STRING_LENGTH, MVL_NA_STRING);
						else
						offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, MVL_NA_STRING_LENGTH, MVL_NA_STRING, *moffset);
					} else {
					const char *bd=CHAR(sch);
					offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, xlength(sch), bd, *moffset);
					}
				break;
			default:
				if(cache!=NULL)mvl_free_named_list(cache);
				error("Cannot convert R type %d to UINT8", TYPEOF(data));
				return(R_NilValue);
				break;
			}
		break;
	case LIBMVL_VECTOR_INT32:
		offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT32, xlength(data), INTEGER(data), *moffset);
		break;
	case LIBMVL_VECTOR_INT64:
		switch(TYPEOF(data)) {
			case RAWSXP: {
//				Rprintf("Writing INT64 from RAW input length %lld output length %lld\n", xlength(data), xlength(data)/8);
 				LIBMVL_OFFSET64 NN=xlength(data);
     				if(NN & 0x7) {
         				error("While writing integer64: raw vector length is not divisible by 8");
         				}
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, NN>>3, RAW(data), *moffset);
				break;
				}
			case REALSXP:
				idata=calloc(xlength(data), sizeof(*idata));
				if(idata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				pd=REAL(data);
				for(i=0;i<xlength(data);i++)
					idata[i]=pd[i];
				
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, xlength(data), idata, *moffset);
				free(idata);
				break;
			case INTSXP:
				idata=calloc(xlength(data), sizeof(*idata));
				if(idata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				pi=INTEGER(data);
				for(i=0;i<xlength(data);i++)
					idata[i]=pi[i];
				
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, xlength(data), idata, *moffset);
				free(idata);
				break;
			default:
				error("can only write raw, double and integer to INT64");
				return(R_NilValue);
			}
		break;
	case LIBMVL_VECTOR_FLOAT:
		fdata=calloc(xlength(data), sizeof(*fdata));
		if(fdata==NULL) {
			error("Out of memory");
			return(R_NilValue);
			}
		pd=REAL(data);
		for(i=0;i<xlength(data);i++)
			fdata[i]=pd[i];
		offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_FLOAT, xlength(data), fdata, *moffset);
		free(fdata);
		break;
	case LIBMVL_VECTOR_DOUBLE:
		switch(TYPEOF(data)) {
			case REALSXP:
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_DOUBLE, xlength(data), REAL(data), *moffset);
				break;
			case INTSXP: {
				LIBMVL_OFFSET64 NN=xlength(data);
				double *pdata=calloc(NN, sizeof(*pdata));
				if(pdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				pi=INTEGER(data);
				for(i=0;i<NN;i++)
					if(pi[i]==NA_INTEGER)
						pdata[i]=NAN;
						else
						pdata[i]=pi[i];
				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_DOUBLE, NN, pdata, *moffset);
				free(pdata);
				break;
				}
			default:
				error("LIBMVL_VECTOR_DOUBLE type is not compatible with R vector of type %d", TYPEOF(data));
				return(R_NilValue);
				break;
			}
		break;
	case LIBMVL_VECTOR_OFFSET64:
		offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_OFFSET64, xlength(data), REAL(data), *moffset);
		break;
#if 0
	case 10000:
		strvec=calloc(xlength(data), sizeof(*strvec));
		if(strvec==NULL) {
			if(cache!=NULL)mvl_free_named_list(cache);
			error("Out of memory");
			return(R_NilValue);
			}
		for(i=0;i<xlength(data);i++) {
			SXP v0=STRING_ELT(data, i);
			ch=CHAR(v0);
			strvec[i]=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, xlength(v0), ch, 0);
			}
		offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_OFFSET64, xlength(data), strvec, *moffset);
		free(strvec);
		break;
#else
	case 10000:
		strvec2=calloc(xlength(data), sizeof(*strvec2));
		strlen2=calloc(xlength(data), sizeof(*strlen2));
		if(strvec2==NULL || strlen2==NULL) {
			free(strvec2);
			free(strlen2);
			if(cache!=NULL)mvl_free_named_list(cache);
			error("Out of memory");
			return(R_NilValue);
			}
		for(i=0;i<xlength(data);i++) {
			SEXP ch=STRING_ELT(data, i);
			if(ch==NA_STRING) {
				strvec2[i]=MVL_NA_STRING;
				strlen2[i]=MVL_NA_STRING_LENGTH;
				} else {
				strvec2[i]=CHAR(ch);
				strlen2[i]=xlength(ch);
				}
			}
		offset=mvl_write_packed_list(libraries[idx].ctx, xlength(data), strlen2, (unsigned char **)strvec2, *moffset);
		free(strvec2);
		free(strlen2);
		break;
#endif
	case 10001:
		if(length(data)!=1) {
			if(cache!=NULL)mvl_free_named_list(cache);
			error("data has to be length 1 string vector");
			return(R_NilValue);
			}
		SEXP sch=STRING_ELT(data, 0);
		if(sch==NA_STRING) 
			offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, MVL_NA_STRING_LENGTH, MVL_NA_STRING, *moffset);
			else {
			ch=CHAR(sch);
			offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, xlength(sch), ch, *moffset);
			}
		break;
		
	case 10002: /* integer64 type support */
		switch(TYPEOF(data)) {
			case REALSXP:
				pd=REAL(data);
				idata=(long long *)pd;

				offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, xlength(data), idata, *moffset);
				break;
			default:
				if(cache!=NULL)mvl_free_named_list(cache);
				error("can only write double to INT64 with type 10002");
				return(R_NilValue);
			}
		break;
	case 10003: /* Array of pointers to strings, with strings hashed to reduced space requirements */
		{
		
		if(cache==NULL)	
			cache=mvl_create_named_list(100);
		if(cache==NULL) {
			error("Out of memory");
			return(R_NilValue);
			}
		mvl_recompute_named_list_hash(cache);
		strvec=calloc(xlength(data), sizeof(*strvec));
		if(strvec==NULL) {
			mvl_free_named_list(cache);
			error("Out of memory");
			return(R_NilValue);
			}

		for(i=0;i<xlength(data);i++) {
			SEXP sch=STRING_ELT(data, i);
			long long len;
			if(sch==NA_STRING) {
				strvec[i]=mvl_write_cached_string(libraries[idx].ctx, MVL_NA_STRING_LENGTH, MVL_NA_STRING);
				continue;
				} else {
				ch=CHAR(sch);
				len=xlength(sch);
				}

			strvec[i]=mvl_find_list_entry(cache, len, ch);
			if(strvec[i]!=LIBMVL_NULL_OFFSET)continue;

			strvec[i]=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, len, ch, 0);

			mvl_add_list_entry(cache, len, ch, strvec[i]);
			}
		offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_OFFSET64, xlength(data), strvec, *moffset);

		mvl_free_named_list(cache);
		cache=NULL;
		free(strvec);
		break;
		}
	case 10004:
		{
		for(LIBMVL_OFFSET64 i=0;i<cache->free;i++)cache->offset[i]=i+1;

		int enum_type=LIBMVL_VECTOR_ENUM_STRING_UINT8;
		
		if(cache->free>=(1<<16))enum_type=LIBMVL_VECTOR_ENUM_STRING_UINT32;
			else
		if(cache->free>=(1<<8))enum_type=LIBMVL_VECTOR_ENUM_STRING_UINT16;

		LIBMVL_OFFSET64 N=xlength(data);
		
		switch(enum_type) {
			case LIBMVL_VECTOR_ENUM_STRING_UINT8:
				{
				unsigned char *codes=calloc(N, sizeof(*codes));
				if(codes==NULL) {
					mvl_free_named_list(cache);
					error("Out of memory");
					return(R_NilValue);
					}
				for(i=0;i<N;i++) {
					SEXP sch=STRING_ELT(data, i);
					long long len;
					if(sch==NA_STRING) {
						codes[i]=0;
						continue;
						} else {
						ch=CHAR(sch);
						len=xlength(sch);
						}
		
					codes[i]=mvl_find_list_entry(cache, len, ch);
					}
				strvec=(LIBMVL_OFFSET64 *)codes;
				break;
				}
			case LIBMVL_VECTOR_ENUM_STRING_UINT16:
				{
				unsigned short *codes=calloc(N, sizeof(*codes));
				if(codes==NULL) {
					mvl_free_named_list(cache);
					error("Out of memory");
					return(R_NilValue);
					}
				for(i=0;i<N;i++) {
					SEXP sch=STRING_ELT(data, i);
					long long len;
					if(sch==NA_STRING) {
						codes[i]=0;
						continue;
						} else {
						ch=CHAR(sch);
						len=xlength(sch);
						}
		
					codes[i]=mvl_find_list_entry(cache, len, ch);
					}
				strvec=(LIBMVL_OFFSET64 *)codes;
				break;
				}
			case LIBMVL_VECTOR_ENUM_STRING_UINT32:
				{
				unsigned int *codes=calloc(N, sizeof(*codes));
				if(codes==NULL) {
					mvl_free_named_list(cache);
					error("Out of memory");
					return(R_NilValue);
					}
				for(i=0;i<N;i++) {
					SEXP sch=STRING_ELT(data, i);
					long long len;
					if(sch==NA_STRING) {
						codes[i]=0;
						continue;
						} else {
						ch=CHAR(sch);
						len=xlength(sch);
						}
		
					codes[i]=mvl_find_list_entry(cache, len, ch);
					}
				strvec=(LIBMVL_OFFSET64 *)codes;
				break;
				}
			default:
				if(cache!=NULL)mvl_free_named_list(cache);
				error("Internal error write_vector(), line %d", __LINE__);
				return(R_NilValue);
				break;
			}

		LIBMVL_OFFSET64 levels_offset=mvl_write_packed_list(libraries[idx].ctx, cache->free, cache->tag_length, cache->tag, 0);
			
		LIBMVL_AUX64_VECTOR_HEADER vh;

		memset(&vh, 0, sizeof(vh));
		
		vh.length=N;
		vh.type=enum_type;
		vh.aux[0]=levels_offset;
		vh.metadata=*moffset;

		offset=mvl_write_vector_vh(libraries[idx].ctx, (LIBMVL_VECTOR_HEADER *)&vh, strvec);

		mvl_free_named_list(cache);
		cache=NULL;
		free(strvec);
		
		break;
		}
	default:
		if(cache!=NULL)mvl_free_named_list(cache);
		error("write_vector: unknown type %d", type);
		return(R_NilValue);
	}
if(cache!=NULL)mvl_free_named_list(cache);
	
ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);
return(ans);
}

SEXP start_write_vector(SEXP idx0, SEXP type0, SEXP expected_length0, SEXP data, SEXP metadata_offset)
{
long i;
int idx, type;
double dmoffset;
LIBMVL_OFFSET64 *moffset=(LIBMVL_OFFSET64 *)&dmoffset;

LIBMVL_OFFSET64 offset, expected_length;
double *doffset=(double *)&offset;
const char *ch;
long long *idata;
float *fdata;
unsigned char *bdata;

double *pd;
int *pi;

SEXP ans, class;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("write_vector first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}

if(length(type0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("write_vector second argument must be a single integer");
	return(R_NilValue);
	}
type=INTEGER(type0)[0];

if(length(expected_length0)!=1) {
	error("third parameter parameter (expected_length0) must be a single real or integer");
	return(R_NilValue);
	}
	
switch(TYPEOF(expected_length0)) {
	case REALSXP:
		expected_length=REAL(expected_length0)[0];
		break;
	case INTSXP:
		expected_length=INTEGER(expected_length0)[0];
		break;
	case NILSXP:
		expected_length=xlength(data);
		break;
	default:
		error("Unknown expected offset R type %d", TYPEOF(expected_length0));
		return(R_NilValue);
	}


libraries[idx].modified=1;

if(length(metadata_offset)<1) {
	*moffset=0;
	} else {
	if(length(metadata_offset)!=1 || TYPEOF(metadata_offset)!=REALSXP) {
		error("Invalid metadata offset");
		}
	dmoffset=REAL(metadata_offset)[0];
	}

switch(type) {
	case LIBMVL_VECTOR_UINT8:
		switch(TYPEOF(data)) {
			case RAWSXP:
				offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, expected_length, xlength(data), RAW(data), *moffset);
				break;
			case INTSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				int *id=INTEGER(data);
				for(i=0;i<xlength(data);i++)bdata[i]=id[i];
				offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, expected_length, xlength(data), bdata, *moffset);
				free(bdata);
				break;
			case LGLSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				int *ld=LOGICAL(data);
				for(i=0;i<xlength(data);i++) {
					bdata[i]=ld[i]==NA_LOGICAL ? 255 : ld[i];
					}
				offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, expected_length, xlength(data), bdata, *moffset);
				free(bdata);
				break;
			case REALSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				double *fd=REAL(data);
				for(i=0;i<xlength(data);i++)bdata[i]=fd[i];
				offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, expected_length, xlength(data), bdata, *moffset);
				free(bdata);
				break;
			case STRSXP:
				if(xlength(data)!=1) {
					error("Can only convert a single string to UINT8");
					return(R_NilValue);
					}
				SEXP ch=STRING_ELT(data, 0);
				if(ch==NA_STRING)
					offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, expected_length, MVL_NA_STRING_LENGTH, MVL_NA_STRING, *moffset);
					else {
					const char *bd=CHAR(ch);
					offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, expected_length, xlength(ch), bd, *moffset);
					}
				break;
			default:
				error("Cannot convert R type %d to UINT8", TYPEOF(data));
				return(R_NilValue);
				break;
			}
		break;
	case LIBMVL_VECTOR_INT32:
		offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT32, expected_length, xlength(data), INTEGER(data), *moffset);
		break;
	case LIBMVL_VECTOR_INT64:
		switch(TYPEOF(data)) {
			case RAWSXP:
//				Rprintf("Writing INT64 from RAW input length %lld output length %lld\n", xlength(data), xlength(data)/8);
				offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, expected_length, xlength(data)/8, RAW(data), *moffset);
				break;
			case REALSXP:
				idata=calloc(xlength(data), sizeof(*idata));
				if(idata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				pd=REAL(data);
				for(i=0;i<xlength(data);i++)
					idata[i]=pd[i];
				
				offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, expected_length, xlength(data), idata, *moffset);
				free(idata);
				break;
			case INTSXP:
				idata=calloc(xlength(data), sizeof(*idata));
				if(idata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				pi=INTEGER(data);
				for(i=0;i<xlength(data);i++)
					idata[i]=pi[i];
				
				offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, expected_length, xlength(data), idata, *moffset);
				free(idata);
				break;
			default:
				error("can only write raw, double and integer to INT64");
				return(R_NilValue);
			}
		break;
	case LIBMVL_VECTOR_FLOAT:
		fdata=calloc(xlength(data), sizeof(*fdata));
		if(fdata==NULL) {
			error("Out of memory");
			return(R_NilValue);
			}
		pd=REAL(data);
		for(i=0;i<xlength(data);i++)
			fdata[i]=pd[i];
		offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_FLOAT, expected_length, xlength(data), fdata, *moffset);
		free(fdata);
		break;
	case LIBMVL_VECTOR_DOUBLE:
		offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_DOUBLE, expected_length, xlength(data), REAL(data), *moffset);
		break;
	case LIBMVL_VECTOR_OFFSET64:
		offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_OFFSET64, expected_length, xlength(data), REAL(data), *moffset);
		break;
#if 0
	case 10000: {
		LIBMVL_OFFSET64 * strvec=calloc(xlength(data), sizeof(*strvec));
		if(strvec==NULL) {
			error("Out of memory");
			return(R_NilValue);
			}
		for(i=0;i<xlength(data);i++) {
			SEXP v=STRING_ELT(data, i);
			ch=CHAR(v);
			strvec[i]=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, xlength(v), ch, 0);
			}
		offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_OFFSET64, xlength(data), strvec, *moffset);
		free(strvec);
		break;
		}
#else
	case 10000:
		error("Rewriting packed lists is not supported");
		return(R_NilValue);
// 		strvec2=calloc(xlength(data), sizeof(*strvec2));
// 		if(strvec2==NULL) {
// 			error("Out of memory");
// 			return(R_NilValue);
// 			}
// 		for(i=0;i<xlength(data);i++) {
// 			strvec2[i]=CHAR(STRING_ELT(data, i));
// 			}
// 		offset=mvl_write_packed_list(libraries[idx].ctx, expected_length, xlength(data), NULL, (char **)strvec2, *moffset);
// 		free(strvec2);
// 		break;
#endif
	case 10001:
		if(length(data)!=1) {
			error("data has to be length 1 string vector");
			return(R_NilValue);
			}
		SEXP sch=STRING_ELT(data, 0);
		if(sch==NA_STRING)
			offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, expected_length, MVL_NA_STRING_LENGTH, MVL_NA_STRING, *moffset);
			else {
			ch=CHAR(sch);
			offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, expected_length, xlength(sch), ch, *moffset);
			}
		break;
	case 10002: /* integer64 type support */
		switch(TYPEOF(data)) {
			case REALSXP:
				pd=REAL(data);
				idata=(long long *)pd;

				offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, expected_length, xlength(data), idata, *moffset);
				break;
			default:
				error("can only write double to INT64 type 10002");
				return(R_NilValue);
			}
		break;
		
	default:
		error("write_vector: unsupported type %d", type);
		return(R_NilValue);
	}
ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);
return(ans);
}

SEXP rewrite_vector(SEXP vec0, SEXP offset, SEXP data)
{
long i;
int idx, type;

LIBMVL_OFFSET64 data_offset, Nelements, chunk_offset;
const char *ch;
long long *idata;
float *fdata;
unsigned char *bdata;
double *ddata;

double *pd;
int *pi;
LIBMVL_VECTOR *vec;

decode_mvl_object(vec0, &idx, &data_offset);
vec=get_mvl_vector(idx, data_offset);

if(vec==NULL) {
	error("Invalid MVL object");
	return(R_NilValue);
	}

if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}
	
if(length(offset)!=1) {
	error("second parameter (offset) must be a single real or integer");
	return(R_NilValue);
	}

switch(TYPEOF(offset)) {
	case REALSXP:
		chunk_offset=REAL(offset)[0]-1;
		break;
	case INTSXP:
		chunk_offset=INTEGER(offset)[0]-1;
		break;
	default:
		error("Unknown offset R type %d", TYPEOF(offset));
		return(R_NilValue);
	}

type=mvl_vector_type(vec);


switch(type) {
	case LIBMVL_PACKED_LIST64:
		Nelements=mvl_vector_length(vec)-1;
		break;
	default:
		Nelements=mvl_vector_length(vec);
		break;		
	}
	
if(chunk_offset+xlength(data)>Nelements) {
	error("Attempt to write past vector end");
	return(R_NilValue);
	}
if(chunk_offset<0) {
	error("Attempt to write before index 1");
	return(R_NilValue);
	}
	

libraries[idx].modified=1;

switch(type) {
	case LIBMVL_VECTOR_UINT8:
		switch(TYPEOF(data)) {
			case RAWSXP:
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), RAW(data));
				break;
			case INTSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				int *id=INTEGER(data);
				for(i=0;i<xlength(data);i++)bdata[i]=id[i];
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), bdata);
				free(bdata);
				break;
			case LGLSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				int *ld=LOGICAL(data);
				for(i=0;i<xlength(data);i++) {
					bdata[i]=ld[i]==NA_LOGICAL ? 255 : ld[i];
					}
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), bdata);
				free(bdata);
				break;
			case REALSXP:
				bdata=calloc(xlength(data), 1);
				if(bdata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				double *fd=REAL(data);
				for(i=0;i<xlength(data);i++)bdata[i]=fd[i];
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), bdata);
				free(bdata);
				break;
			case STRSXP:
				if(xlength(data)!=1) {
					error("Can only convert a single string to UINT8");
					return(R_NilValue);
					}
				SEXP ch=STRING_ELT(data, 0);
				if(ch==NA_STRING)
					mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, MVL_NA_STRING_LENGTH, MVL_NA_STRING);
					else {
					const char *bd=CHAR(ch);
					mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(ch), bd);
					}
				break;
			default:
				error("Cannot convert R type %d to UINT8", TYPEOF(data));
				return(R_NilValue);
				break;
			}
		break;
	case LIBMVL_VECTOR_INT32:
		mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), INTEGER(data));
		break;
	case LIBMVL_VECTOR_INT64:
		switch(TYPEOF(data)) {
			case RAWSXP:
//				Rprintf("Writing INT64 from RAW input length %lld output length %lld\n", xlength(data), xlength(data)/8);
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data)/8, RAW(data));
				break;
			case REALSXP:
				idata=calloc(xlength(data), sizeof(*idata));
				if(idata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				pd=REAL(data);
				for(i=0;i<xlength(data);i++)
					idata[i]=pd[i];
				
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), idata);
				free(idata);
				break;
			case INTSXP:
				idata=calloc(xlength(data), sizeof(*idata));
				if(idata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				pi=INTEGER(data);
				for(i=0;i<xlength(data);i++)
					idata[i]=pi[i];
				
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), idata);
				free(idata);
				break;
			default:
				error("can only write raw, double and integer to INT64");
				return(R_NilValue);
			}
		break;
	case LIBMVL_VECTOR_FLOAT:
		fdata=calloc(xlength(data), sizeof(*fdata));
		if(fdata==NULL) {
			error("Out of memory");
			return(R_NilValue);
			}
		switch(TYPEOF(data)) {
			case REALSXP:
				pd=REAL(data);
				for(i=0;i<xlength(data);i++)
					fdata[i]=pd[i];
				break;
			case INTSXP:
				pi=INTEGER(data);
				for(i=0;i<xlength(data);i++)
					fdata[i]=pi[i];
				break;
			default:
				error("Cannot convert R type %d to floating point", TYPEOF(data));
				return(R_NilValue);
			}
				
		mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), fdata);
		free(fdata);
		break;
	case LIBMVL_VECTOR_DOUBLE:
		switch(TYPEOF(data)) {
			case REALSXP:
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), REAL(data));
				break;
			case INTSXP: {
				ddata=calloc(xlength(data), sizeof(*ddata));
				if(ddata==NULL) {
					error("Out of memory");
					return(R_NilValue);
					}
				pi=INTEGER(data);
				for(i=0;i<xlength(data);i++)
					ddata[i]=pi[i];
				mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), ddata);
				free(ddata);
				break;
				}
			default:
				error("Cannot convert R type %d to floating point", TYPEOF(data));
				return(R_NilValue);
			}
		break;
	case LIBMVL_VECTOR_OFFSET64:
		mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(data), REAL(data));
		break;
#if 0
	case 10000: {
		LIBMVL_OFFSET64 *strvec=calloc(xlength(data), sizeof(*strvec));
		if(strvec==NULL) {
			error("Out of memory");
			return(R_NilValue);
			}
		for(i=0;i<xlength(data);i++) {
			SEXP v0=STRING_ELT(data, i);
			ch=CHAR(v0);
			strvec[i]=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, xlength(v0), ch, 0);
			}
		offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_OFFSET64, xlength(data), strvec, *moffset);
		free(strvec);
		break;
		}
#else
		/* Rewriting packed lists is not supported */
// 	case 10000:
// 		strvec2=calloc(xlength(data), sizeof(*strvec2));
// 		if(strvec2==NULL) {
// 			error("Out of memory");
// 			return(R_NilValue);
// 			}
// 		for(i=0;i<xlength(data);i++) {
// 			strvec2[i]=CHAR(STRING_ELT(data, i));
// 			}
// 		mvl_rewrite_packed_list(libraries[idx].ctx, data_offset, chunk_offset, xlength(data), NULL, (char **)strvec2);
// 		free(strvec2);
// 		break;
#endif
	case LIBMVL_VECTOR_CSTRING:
		if(length(data)!=1) {
			error("data has to be length 1 string vector");
			return(R_NilValue);
			}
		SEXP sch=STRING_ELT(data, 0);
		if(sch==NA_STRING)
			mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, MVL_NA_STRING_LENGTH, MVL_NA_STRING);
			else {
			ch=CHAR(sch);
			mvl_rewrite_vector(libraries[idx].ctx, type, data_offset, chunk_offset, xlength(sch), ch);
			}
		break;
		
	default:
		error("write_vector: unsupported type %d", type);
		return(R_NilValue);
	}
return(R_NilValue);
}

SEXP fused_write_vector(SEXP idx0, SEXP type0, SEXP data_list, SEXP metadata_offset)
{
LIBMVL_OFFSET64 i, j, k;
int idx, data_idx, type;
double dmoffset;
LIBMVL_OFFSET64 *moffset=(LIBMVL_OFFSET64 *)&dmoffset;

LIBMVL_OFFSET64 offset, char_offset, data_offset, vec_idx, char_idx;
double *doffset=(double *)&offset;
const char *ch;
LIBMVL_OFFSET64 *strvec;
long long *idata;
float *fdata;
SEXP data, sch;

double *pd;
int *pi;
unsigned char *pc;
LIBMVL_OFFSET64 total_length, char_total_length;
LIBMVL_NAMED_LIST *cache=NULL;

LIBMVL_VECTOR *vec;

unsigned int *code_map=NULL;

SEXP ans, class;

int enum_type=0;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("fused_write_vector first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}
	
if(TYPEOF(data_list)!=VECSXP) {
	error("fused_write_vector third argument must be a list of data to write out");
	return(R_NilValue);
	}

if(length(type0)<1) {
	type=-1;
	} else {
	if(length(type0)!=1 || TYPEOF(type0)!=INTSXP) {
		error("fused_write_vector second argument must be a single integer or NULL");
		return(R_NilValue);
		}
	type=INTEGER(type0)[0];
	if(type>=LIBMVL_VECTOR_ENUM_STRING_UINT2 && type<=LIBMVL_VECTOR_ENUM_STRING_UINT32)
		type=10004;
	}

int orig_type=type;

offset=LIBMVL_NULL_OFFSET;

if(type==LIBMVL_PACKED_LIST64)type=10000;

/* Determine type automatically and check compatibility */
for(LIBMVL_OFFSET64 i=0;i<xlength(data_list);i++) {
	data=PROTECT(VECTOR_ELT(data_list, i));
	switch(TYPEOF(data)) {
		case STRSXP:
			if(type<0)
				type=10004;
				else 
			if(!(type==10004 || type==10000 || (type>=LIBMVL_VECTOR_ENUM_STRING_UINT2 && type<=LIBMVL_VECTOR_ENUM_STRING_UINT32))) {
				UNPROTECT(1);
				error("STRSXP of item %lld is not compatible with type %d", i, type);
				return(R_NilValue);
				}
			break;
		case INTSXP:
			if(type<0 || type==LIBMVL_VECTOR_UINT8) {
				if(orig_type<0)type=LIBMVL_VECTOR_INT32;
				} else
			if(!(type==LIBMVL_VECTOR_INT32 || 
				type==LIBMVL_VECTOR_INT64 ||
				type==LIBMVL_VECTOR_DOUBLE
				)) {
				UNPROTECT(1);
				error("INTSXP of item %lld is not compatible with type %d", i, type);
				return(R_NilValue);					
				}
			break;
		case REALSXP:
			if(type<0 || type==LIBMVL_VECTOR_DOUBLE) {
				if(Rf_inherits(data, "MVL_OFFSET"))type=LIBMVL_VECTOR_OFFSET64;
					else
				if(Rf_inherits(data, "integer64"))type=10002;
				}
			if(type<0 || type==LIBMVL_VECTOR_INT32 || type==LIBMVL_VECTOR_FLOAT || type==LIBMVL_VECTOR_UINT8) {
				if(orig_type<0) {
					if(Rf_inherits(data, "integer64"))type=10002;
						else
						type=LIBMVL_VECTOR_DOUBLE;
					}
				} else
			if(!(type==LIBMVL_VECTOR_INT64
			 	|| type==LIBMVL_VECTOR_DOUBLE
				|| type==10002
				|| type==LIBMVL_VECTOR_OFFSET64
				)) {
				UNPROTECT(1);
				error("REALSXP of item %lld is not compatible with type %d", i, type);
				return(R_NilValue);					
				}
			break;
		case LGLSXP:
			if(type<0)
				type=LIBMVL_VECTOR_UINT8;
				else
			if(!(type==LIBMVL_VECTOR_INT64 || 
				type==LIBMVL_VECTOR_INT32 ||
				type==LIBMVL_VECTOR_UINT8 ||
				type==LIBMVL_VECTOR_DOUBLE
				)) {
				UNPROTECT(1);
				error("LGLSXP of item %lld is not compatible with type %d", i, type);
				return(R_NilValue);					
				}
			break;
		case RAWSXP:
			if(type<0)
				type=LIBMVL_VECTOR_UINT8;
				else
			if(!(type==LIBMVL_VECTOR_INT64
			 	|| type==LIBMVL_VECTOR_INT32
			 	|| type==LIBMVL_VECTOR_UINT8
			 	|| type==LIBMVL_VECTOR_DOUBLE
				)) {
				UNPROTECT(1);
				error("RAWSXP of item %lld is not compatible with type %d", i, type);
				return(R_NilValue);					
				}
			break;
		case VECSXP:
			decode_mvl_object(data, &data_idx, &data_offset);
			vec=get_mvl_vector(data_idx, data_offset);

			if(vec==NULL) {
				if(!Rf_inherits(data, "MVL_OBJECT"))
					error("Cannot write ordinary lists");
					else
					error("Invalid MVL_OBJECT");
				return(R_NilValue);				
				}

			if(type<0) {
				type=mvl_vector_type(vec);
				switch(type) {
					case LIBMVL_PACKED_LIST64:
					case LIBMVL_VECTOR_ENUM_STRING_UINT2:
					case LIBMVL_VECTOR_ENUM_STRING_UINT4:
					case LIBMVL_VECTOR_ENUM_STRING_UINT8:
					case LIBMVL_VECTOR_ENUM_STRING_UINT16:
					case LIBMVL_VECTOR_ENUM_STRING_UINT32:
						type=10004;
						break;
					default:
						break;
					}
				} else
			if(type!=mvl_vector_type(vec)) {
			switch(mvl_vector_type(vec)) {
				case LIBMVL_VECTOR_UINT8:
					UNPROTECT(1);
					error("MVLVECTOR of type %d item %lld is not compatible with type %d", mvl_vector_type(vec), i, type);
					return(R_NilValue);					
					break;
				case LIBMVL_VECTOR_INT32:
					if(!(type==LIBMVL_VECTOR_DOUBLE || type==LIBMVL_VECTOR_INT64)) {
						UNPROTECT(1);
						error("MVLVECTOR of type %d item %lld is not compatible with type %d", mvl_vector_type(vec), i, type);
						return(R_NilValue);					
						}
					break;
				case LIBMVL_VECTOR_INT64:
					if(!(type==10002)) {
						UNPROTECT(1);
						error("MVLVECTOR of type %d item %lld is not compatible with type %d", mvl_vector_type(vec), i, type);
						return(R_NilValue);					
						}
					break;
				case LIBMVL_VECTOR_FLOAT:
					if(!(type==LIBMVL_VECTOR_DOUBLE)) {
						UNPROTECT(1);
						error("MVLVECTOR of type %d item %lld is not compatible with type %d", mvl_vector_type(vec), i, type);
						return(R_NilValue);					
						}
					break;
				case LIBMVL_PACKED_LIST64:
				case LIBMVL_VECTOR_ENUM_STRING_UINT2:
				case LIBMVL_VECTOR_ENUM_STRING_UINT4:
				case LIBMVL_VECTOR_ENUM_STRING_UINT8:
				case LIBMVL_VECTOR_ENUM_STRING_UINT16:
				case LIBMVL_VECTOR_ENUM_STRING_UINT32:
					if(!(type==10000 || type==10004 || type==LIBMVL_PACKED_LIST64 ||
						(type>=LIBMVL_VECTOR_ENUM_STRING_UINT2 && type<=LIBMVL_VECTOR_ENUM_STRING_UINT32))) {
						UNPROTECT(1);
						error("MVLVECTOR of type %d item %lld is not compatible with type %d", mvl_vector_type(vec), i, type);
						return(R_NilValue);					
						}
					break;
				default:
					UNPROTECT(1);
					error("MVLVECTOR of type %d item %lld is not compatible with type %d", mvl_vector_type(vec), i, type);
					return(R_NilValue);					
					break;
				}
			}

			break;
		default: 
			UNPROTECT(1);
			error("Unrecognized type=%d of item %lld", TYPEOF(data), i);
			return(R_NilValue);				
			
		}
	UNPROTECT(1);
	}

if(type==10004) {
	SEXP *data0=calloc(xlength(data_list), sizeof(*data0));
	LIBMVL_VECTOR **vec=calloc(xlength(data_list), sizeof(*vec));
	int *library_idx=calloc(xlength(data_list), sizeof(*library_idx));
	if(data0==NULL || vec==NULL || library_idx==NULL) {
		free(data0);
		free(vec);
		free(library_idx);
		error("Out of memory");
		return(R_NilValue);
		}
	
	LIBMVL_OFFSET64 count_data=0, count_vec=0;
	
	for(LIBMVL_OFFSET64 i=0;i<xlength(data_list);i++) {
		data=PROTECT(VECTOR_ELT(data_list, i));

		if(TYPEOF(data)==VECSXP) {
			decode_mvl_object(data, &data_idx, &data_offset);
			vec[count_vec]=get_mvl_vector(data_idx, data_offset);
			library_idx[count_vec]=data_idx;
			count_vec++;
			UNPROTECT(1);
			} else {
			data0[count_data]=data;
			count_data++;
			}
		
		}
	cache=is_enum_vector_optimal(count_data, data0, count_vec, vec, library_idx);

	if(cache==NULL)type=10000;
		else mvl_sort_named_list(cache);
	
	if(count_data)UNPROTECT(count_data);
	free(data0);
	free(vec);
	free(library_idx);
	}


libraries[idx].modified=1;

if(length(metadata_offset)<1) {
	*moffset=0;
	} else {
	if(length(metadata_offset)!=1 || TYPEOF(metadata_offset)!=REALSXP) {
		if(cache!=NULL)mvl_free_named_list(cache);
		error("Invalid metadata offset");
		}
	dmoffset=REAL(metadata_offset)[0];
	}

total_length=0;
char_total_length=0;
for(k=0;k<xlength(data_list);k++) {
	data=PROTECT(VECTOR_ELT(data_list, k));
	
	if(TYPEOF(data)==STRSXP) {
		total_length+=xlength(data);
		switch(type) {
			case LIBMVL_PACKED_LIST64:
			case 10000:
				for(i=0;i<xlength(data);i++) {
					sch=STRING_ELT(data, i);
					if(sch==NA_STRING)
						char_total_length+=MVL_NA_STRING_LENGTH;
						else
						char_total_length+=xlength(sch);
					}
				break;
			default:
				break;
			}
		UNPROTECT(1);
		continue;
		}
	
	if(TYPEOF(data)!=VECSXP) {
		if(TYPEOF(data)==RAWSXP) {
			LIBMVL_OFFSET64 NN=xlength(data);
			LIBMVL_OFFSET64 element_size=mvl_element_size(type);
			if(element_size<1) {
				switch(type) {
					case 10000:
					case 10004:
						element_size=1;
						break;
					default:
						UNPROTECT(1);
						error("Raw vector is not compatible with type %d", type);
						break;
					}
				}
			if(NN % element_size) {
				UNPROTECT(1);
				error("Raw vector length needs to be divisible by %d to suit type %d", mvl_element_size(type), type);
				}
			total_length+=NN/element_size;
			UNPROTECT(1);
			continue;			
			} else {
			total_length+=xlength(data);
			UNPROTECT(1);
			continue;
			}
		}
	decode_mvl_object(data, &data_idx, &data_offset);
	UNPROTECT(1);
	vec=get_mvl_vector(data_idx, data_offset);
	
	if(vec==NULL) {
		if(cache!=NULL)mvl_free_named_list(cache);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
	if(mvl_vector_type(vec)!=type) {
		switch(type) {
			case 10000:
				switch(mvl_vector_type(vec)) {
					case LIBMVL_PACKED_LIST64: {
						if(mvl_vector_length(vec)<1) {
							error("Invalid MVL packed list");
							return(R_NilValue);
							}
						//Rprintf("STRVEC length %ld\n", mvl_vector_length(vec));
						total_length+=mvl_vector_length(vec)-1;
						char_total_length+=mvl_vector_data_offset(vec)[mvl_vector_length(vec)-1]-mvl_vector_data_offset(vec)[0];
						break;
						}
					case LIBMVL_VECTOR_ENUM_STRING_UINT8: 
						{
						total_length+=mvl_vector_length(vec);
						
						unsigned char *codes=mvl_vector_data_uint8(vec);
						unsigned char code;
		
						
						LIBMVL_OFFSET64 levels_offset=mvl_vector_enum_levels(vec);
					
						LIBMVL_VECTOR * levels=(LIBMVL_VECTOR *)((unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx)+levels_offset);
						LIBMVL_OFFSET64 nlevels=mvl_vector_nentries(levels);
						
						for(LIBMVL_OFFSET64 i=0;i<mvl_vector_length(vec);i++) {
							code=codes[i];
							if(!code || code>nlevels) {
								char_total_length+=MVL_NA_STRING_LENGTH;
								continue;
								}
							code--;
							LIBMVL_OFFSET64 len=mvl_packed_list_get_entry_bytelength(levels, code);
							char_total_length+=len;
							}
						break;
						}
					case LIBMVL_VECTOR_ENUM_STRING_UINT16: 
						{
						total_length+=mvl_vector_length(vec);
						
						unsigned short *codes=mvl_vector_data_uint16(vec);
						unsigned short code;
		
						
						LIBMVL_OFFSET64 levels_offset=mvl_vector_enum_levels(vec);
					
						LIBMVL_VECTOR * levels=(LIBMVL_VECTOR *)((unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx)+levels_offset);
						LIBMVL_OFFSET64 nlevels=mvl_vector_nentries(levels);
						
						for(LIBMVL_OFFSET64 i=0;i<mvl_vector_length(vec);i++) {
							code=codes[i];
							if(!code || code>nlevels) {
								char_total_length+=MVL_NA_STRING_LENGTH;
								continue;
								}
							code--;
							LIBMVL_OFFSET64 len=mvl_packed_list_get_entry_bytelength(levels, code);
							char_total_length+=len;
							}
						break;
						}
					case LIBMVL_VECTOR_ENUM_STRING_UINT32: 
						{
						total_length+=mvl_vector_length(vec);
						
						unsigned int *codes=mvl_vector_data_uint32(vec);
						unsigned int code;

						
						LIBMVL_OFFSET64 levels_offset=mvl_vector_enum_levels(vec);
					
						LIBMVL_VECTOR * levels=(LIBMVL_VECTOR *)((unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx)+levels_offset);
						LIBMVL_OFFSET64 nlevels=mvl_vector_nentries(levels);
						
						for(LIBMVL_OFFSET64 i=0;i<mvl_vector_length(vec);i++) {
							code=codes[i];
							if(!code || code>nlevels) {
								char_total_length+=MVL_NA_STRING_LENGTH;
								continue;
								}
							code--;
							LIBMVL_OFFSET64 len=mvl_packed_list_get_entry_bytelength(levels, code);
							char_total_length+=len;
							}
						break;
						}
					default: 
						error("Cannot convert MVL object to character");
						return(R_NilValue);
					}
				break;
			case 10002: /* integer64 type support */
				if(mvl_vector_type(vec)!=LIBMVL_VECTOR_INT64) {
					error("Cannot convert MVL object to integer64");
					return(R_NilValue);
					}
				total_length+=mvl_vector_length(vec);
				break;
			case 10003: /* list of strings */
				if(mvl_vector_type(vec)!=LIBMVL_VECTOR_OFFSET64) {
					if(cache!=NULL)mvl_free_named_list(cache);
					error("Cannot convert MVL object to list of strings");
					return(R_NilValue);
					}
				total_length+=mvl_vector_length(vec);
				break;
			case LIBMVL_VECTOR_ENUM_STRING_UINT8: 
			case LIBMVL_VECTOR_ENUM_STRING_UINT16: 
			case LIBMVL_VECTOR_ENUM_STRING_UINT32: 
			case 10004:
				switch(mvl_vector_type(vec)) {
					case LIBMVL_PACKED_LIST64: {
						total_length+=mvl_vector_length(vec)-1;
						break;
						}
					case LIBMVL_VECTOR_ENUM_STRING_UINT8: 
					case LIBMVL_VECTOR_ENUM_STRING_UINT16: 
					case LIBMVL_VECTOR_ENUM_STRING_UINT32: 
						{
						total_length+=mvl_vector_length(vec);
						break;
						}
					default:
						if(cache!=NULL)mvl_free_named_list(cache);
						error("Cannot convert MVL object to list of strings");
						return(R_NilValue);
					}
				break;
			default:
				error("Internal conversion between types of MVL objects is not supported yet");
				return(R_NilValue);
			}
		} else {
		total_length+=mvl_vector_length(vec);
		}
	}

switch(type) {
	case 10000:
		char_offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_total_length, 0, NULL, LIBMVL_NO_METADATA);
		if(char_offset==LIBMVL_NULL_OFFSET) {
			if(cache!=NULL)mvl_free_named_list(cache);
			error("Cannot start vector");
			return(R_NilValue);
			}
		
		char_offset+=sizeof(LIBMVL_VECTOR_HEADER);
		total_length++;
		offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_PACKED_LIST64, total_length, 1, &char_offset, *moffset);
		//Rprintf("packed_list: %ld %ld %ld %ld\n", total_length, char_total_length, offset, char_offset);
		vec_idx=1;
		char_idx=0;
		break;
	case 10002:
		offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, total_length, 0, NULL, *moffset);
		vec_idx=0;
		char_idx=0;
		break;
	case 10003:
		offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_OFFSET64, total_length, 0, NULL, *moffset);
		vec_idx=0;
		char_idx=0;
		break;
	case LIBMVL_VECTOR_ENUM_STRING_UINT8: 
	case LIBMVL_VECTOR_ENUM_STRING_UINT16: 
	case LIBMVL_VECTOR_ENUM_STRING_UINT32: 
	case 10004:
		{
		for(LIBMVL_OFFSET64 i=0;i<cache->free;i++)cache->offset[i]=i+1;

		code_map=calloc(cache->free, sizeof(*code_map));
		if(code_map==NULL) {
			mvl_free_named_list(cache);
			error("Out of memory");
			return(R_NilValue);						
			}
		
		LIBMVL_OFFSET64 levels_offset=mvl_write_packed_list(libraries[idx].ctx, cache->free, cache->tag_length, cache->tag, 0);
		if(levels_offset==LIBMVL_NULL_OFFSET) {
			free(code_map);
			if(cache!=NULL)mvl_free_named_list(cache);
			error("Cannot start vector");
			return(R_NilValue);
			}
		
		enum_type=LIBMVL_VECTOR_ENUM_STRING_UINT8;
                
                if(cache->free>=(1<<16))enum_type=LIBMVL_VECTOR_ENUM_STRING_UINT32;
                        else
                if(cache->free>=(1<<8))enum_type=LIBMVL_VECTOR_ENUM_STRING_UINT16;
		
		LIBMVL_AUX64_VECTOR_HEADER vh;
		memset(&vh, 0, sizeof(vh));
		vh.type=enum_type; 
		vh.length=total_length;
		vh.aux[0]=levels_offset;
		vh.metadata=*moffset;
		offset=mvl_start_write_vector_vh(libraries[idx].ctx, (LIBMVL_VECTOR_HEADER *)&vh, 0, NULL);
		vec_idx=0;
		char_idx=0;
		break;
		}
	default:
		offset=mvl_start_write_vector(libraries[idx].ctx, type, total_length, 0, NULL, *moffset);
		vec_idx=0;
		char_idx=0;
		break;
	}

if(offset==LIBMVL_NULL_OFFSET) {
	free(code_map);
	if(cache!=NULL)mvl_free_named_list(cache);
	error("Cannot start vector");
	return(R_NilValue);
	}

for(k=0;k<xlength(data_list);k++) {
	data=PROTECT(VECTOR_ELT(data_list, k));

	if(TYPEOF(data)==VECSXP) {
		decode_mvl_object(data, &data_idx, &data_offset);
		vec=get_mvl_vector(data_idx, data_offset);
		
		if(mvl_vector_type(vec)==type && !(type==10004 || type==10000 || (type>=LIBMVL_VECTOR_ENUM_STRING_UINT2 && type<=LIBMVL_VECTOR_ENUM_STRING_UINT32))) {
			mvl_rewrite_vector(libraries[idx].ctx, type, offset, vec_idx, mvl_vector_length(vec), (mvl_vector_data_uint8(vec)));
			vec_idx+=mvl_vector_length(vec);
			UNPROTECT(1);
			continue;
			}

		switch(type) {
			case LIBMVL_VECTOR_INT32:
				break;
			case LIBMVL_VECTOR_INT64:
				break;
			case LIBMVL_VECTOR_FLOAT:
				break;
			case LIBMVL_VECTOR_DOUBLE:
				break;
			case 10000:
				switch(mvl_vector_type(vec)) {
					case LIBMVL_PACKED_LIST64: {
						pc=(unsigned char *)get_mvl_vector(data_idx, mvl_vector_data_offset(vec)[0]-sizeof(LIBMVL_VECTOR_HEADER));
						if(pc==NULL) {
							UNPROTECT(1);
							error("Invalid packed list");
							return(R_NilValue);
							}
						pc+=sizeof(LIBMVL_VECTOR_HEADER);
						mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_idx, mvl_vector_data_offset(vec)[mvl_vector_length(vec)-1]-mvl_vector_data_offset(vec)[0], pc);
						//Rprintf("s# %ld %ld\n", vec_idx, char_idx);
		
						#define REWRITE_BUF_SIZE (1024*1024)
						
						strvec=calloc(REWRITE_BUF_SIZE, sizeof(*strvec));
						if(strvec==NULL) {
							UNPROTECT(1);
							error("Out of memory");
							return(R_NilValue);
							}
						
						for(j=1;j<mvl_vector_length(vec);j+=REWRITE_BUF_SIZE) {
							for(i=0;i+j<mvl_vector_length(vec) && i<REWRITE_BUF_SIZE;i++)
								strvec[i]=char_offset+char_idx+(mvl_vector_data_offset(vec)[j+i]-mvl_vector_data_offset(vec)[0]);
							i=j+REWRITE_BUF_SIZE>=mvl_vector_length(vec) ? mvl_vector_length(vec)-j : REWRITE_BUF_SIZE;
							mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_PACKED_LIST64, offset, vec_idx, i, strvec);
							vec_idx+=i;
							}
							
		
						/* ODOT: all offsets need to shift by char_idx-mvl_vector_data_offset(vec)[0] */
		
						char_idx+=mvl_vector_data_offset(vec)[mvl_vector_length(vec)-1]-mvl_vector_data_offset(vec)[0];
						//Rprintf("s#2 %ld %ld\n", vec_idx, char_idx);
		
						free(strvec);
						#undef REWRITE_BUF_SIZE
						break;
						}
					case LIBMVL_VECTOR_ENUM_STRING_UINT8: 
						{
						unsigned char *codes=mvl_vector_data_uint8(vec);
						unsigned char code;
		
						LIBMVL_OFFSET64 nentries=mvl_vector_length(vec);
						
						unsigned char *levels_data=(unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx);
						
						LIBMVL_OFFSET64 levels_offset=mvl_vector_enum_levels(vec);
					
						LIBMVL_VECTOR * levels=(LIBMVL_VECTOR *)((unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx)+levels_offset);
						LIBMVL_OFFSET64 nlevels=mvl_vector_nentries(levels);
						
						#define REWRITE_BUF_SIZE (1024*1024)
						
						strvec=calloc(REWRITE_BUF_SIZE, sizeof(*strvec));
						if(strvec==NULL) {
							UNPROTECT(1);
							error("Out of memory");
							return(R_NilValue);
							}

						LIBMVL_OFFSET64 char_buf_free=0, char_buf_size=REWRITE_BUF_SIZE;
						unsigned char *char_buf=calloc(char_buf_size, sizeof(*char_buf));
						if(char_buf==NULL) {
							free(strvec);
							error("Out of memory");
							return(R_NilValue);				
							}
			
						LIBMVL_OFFSET64 char_buf_start=char_idx;
						
						for(j=0;j<nentries;j+=REWRITE_BUF_SIZE) {
							for(i=0;i+j<nentries && i<REWRITE_BUF_SIZE;i++) {
								code=codes[i+j];
								LIBMVL_OFFSET64 len;
								if(!code || code>nlevels) {
									ch=MVL_NA_STRING;
									len=MVL_NA_STRING_LENGTH;
									} else {
									code--;
									len=mvl_packed_list_get_entry_bytelength(levels, code);
									ch=(char *)mvl_packed_list_get_entry(levels, levels_data, code);
									}

								if(len+char_buf_free>char_buf_size) {
									if(char_buf_free>0)mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_buf_start, char_buf_free, char_buf);
									char_buf_start=char_idx;
									char_buf_free=0;
									}
			
								if(len>char_buf_size) {			
									mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_idx, len, ch);
									char_buf_start+=len;
									} else {
									memcpy(&(char_buf[char_buf_free]), ch, len);
									char_buf_free+=len;
									}								
								strvec[i]=char_offset+char_idx+len;
								char_idx+=len;
								}
							i=j+REWRITE_BUF_SIZE>=nentries ? nentries-j : REWRITE_BUF_SIZE;
							mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_PACKED_LIST64, offset, vec_idx, i, strvec);
							vec_idx+=i;
							continue;
							}
						if(char_buf_free>0) {
							mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_buf_start, char_buf_free, char_buf);
							char_buf_start=char_idx;
							char_buf_free=0;				
							}
						free(strvec);
						free(char_buf);
						#undef REWRITE_BUF_SIZE
						break;
						}
					case LIBMVL_VECTOR_ENUM_STRING_UINT16: 
						{
						unsigned short *codes=mvl_vector_data_uint16(vec);
						unsigned short code;
		
						LIBMVL_OFFSET64 nentries=mvl_vector_length(vec);
						
						unsigned char *levels_data=(unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx);
						
						LIBMVL_OFFSET64 levels_offset=mvl_vector_enum_levels(vec);
					
						LIBMVL_VECTOR * levels=(LIBMVL_VECTOR *)((unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx)+levels_offset);
						LIBMVL_OFFSET64 nlevels=mvl_vector_nentries(levels);
						
						#define REWRITE_BUF_SIZE (1024*1024)
						
						strvec=calloc(REWRITE_BUF_SIZE, sizeof(*strvec));
						if(strvec==NULL) {
							UNPROTECT(1);
							error("Out of memory");
							return(R_NilValue);
							}
						
						LIBMVL_OFFSET64 char_buf_free=0, char_buf_size=REWRITE_BUF_SIZE;
						unsigned char *char_buf=calloc(char_buf_size, sizeof(*char_buf));
						if(char_buf==NULL) {
							free(strvec);
							error("Out of memory");
							return(R_NilValue);				
							}
			
						LIBMVL_OFFSET64 char_buf_start=char_idx;
						
						for(j=0;j<nentries;j+=REWRITE_BUF_SIZE) {
							for(i=0;i+j<nentries && i<REWRITE_BUF_SIZE;i++) {
								code=codes[i+j];
								LIBMVL_OFFSET64 len;
								if(!code || code>nlevels) {
									ch=MVL_NA_STRING;
									len=MVL_NA_STRING_LENGTH;
									} else {
									code--;
									len=mvl_packed_list_get_entry_bytelength(levels, code);
									ch=(char *)mvl_packed_list_get_entry(levels, levels_data, code);
									}

								if(len+char_buf_free>char_buf_size) {
									if(char_buf_free>0)mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_buf_start, char_buf_free, char_buf);
									char_buf_start=char_idx;
									char_buf_free=0;
									}
			
								if(len>char_buf_size) {			
									mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_idx, len, ch);
									char_buf_start+=len;
									} else {
									memcpy(&(char_buf[char_buf_free]), ch, len);
									char_buf_free+=len;
									}
								strvec[i]=char_offset+char_idx+len;
								char_idx+=len;
								}
							i=j+REWRITE_BUF_SIZE>=nentries ? nentries-j : REWRITE_BUF_SIZE;
							mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_PACKED_LIST64, offset, vec_idx, i, strvec);
							vec_idx+=i;
							continue;
							}
						if(char_buf_free>0) {
							mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_buf_start, char_buf_free, char_buf);
							char_buf_start=char_idx;
							char_buf_free=0;				
							}
						free(strvec);
						free(char_buf);
						#undef REWRITE_BUF_SIZE
						break;
						}
					case LIBMVL_VECTOR_ENUM_STRING_UINT32: 
						{
						unsigned int *codes=mvl_vector_data_uint32(vec);
						unsigned int code;

						LIBMVL_OFFSET64 nentries=mvl_vector_length(vec);

						unsigned char *levels_data=(unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx);
						
						LIBMVL_OFFSET64 levels_offset=mvl_vector_enum_levels(vec);
					
						LIBMVL_VECTOR * levels=(LIBMVL_VECTOR *)((unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx)+levels_offset);
						LIBMVL_OFFSET64 nlevels=mvl_vector_nentries(levels);
						
						#define REWRITE_BUF_SIZE (1024*1024)
						
						strvec=calloc(REWRITE_BUF_SIZE, sizeof(*strvec));
						if(strvec==NULL) {
							UNPROTECT(1);
							error("Out of memory");
							return(R_NilValue);
							}
						
						LIBMVL_OFFSET64 char_buf_free=0, char_buf_size=REWRITE_BUF_SIZE;
						unsigned char *char_buf=calloc(char_buf_size, sizeof(*char_buf));
						if(char_buf==NULL) {
							free(strvec);
							error("Out of memory");
							return(R_NilValue);				
							}
			
						LIBMVL_OFFSET64 char_buf_start=char_idx;
						
						for(j=0;j<nentries;j+=REWRITE_BUF_SIZE) {
							for(i=0;i+j<nentries && i<REWRITE_BUF_SIZE;i++) {
								code=codes[i+j];
								LIBMVL_OFFSET64 len;
								if(!code || code>nlevels) {
									ch=MVL_NA_STRING;
									len=MVL_NA_STRING_LENGTH;
									} else {
									code--;
									len=mvl_packed_list_get_entry_bytelength(levels, code);
									ch=(char *)mvl_packed_list_get_entry(levels, levels_data, code);
									}

								if(len+char_buf_free>char_buf_size) {
									if(char_buf_free>0)mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_buf_start, char_buf_free, char_buf);
									char_buf_start=char_idx;
									char_buf_free=0;
									}
			
								if(len>char_buf_size) {			
									mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_idx, len, ch);
									char_buf_start+=len;
									} else {
									memcpy(&(char_buf[char_buf_free]), ch, len);
									char_buf_free+=len;
									}
								strvec[i]=char_offset+char_idx+len;
								char_idx+=len;
								}
							i=j+REWRITE_BUF_SIZE>=nentries ? nentries-j : REWRITE_BUF_SIZE;
							mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_PACKED_LIST64, offset, vec_idx, i, strvec);
							vec_idx+=i;
							continue;
							}
						if(char_buf_free>0) {
							mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_buf_start, char_buf_free, char_buf);
							char_buf_start=char_idx;
							char_buf_free=0;				
							}
						free(strvec);
						free(char_buf);
						#undef REWRITE_BUF_SIZE
						break;
						}
					default: 
						error("Cannot fuse LIBMVL vector of type %d to packed list", mvl_vector_type(vec));
						return(R_NilValue);
					}
				break;
			case 10002:
				mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, vec_idx, mvl_vector_length(vec), (mvl_vector_data_uint8(vec)));
				vec_idx+=mvl_vector_length(vec);
				break;
			case 10003:
				//Rprintf("s# %ld %ld\n", vec_idx, char_idx);

				#define REWRITE_BUF_SIZE (1024*1024)

				strvec=calloc(REWRITE_BUF_SIZE, sizeof(*strvec));
				if(strvec==NULL) {
					UNPROTECT(1);
					error("Out of memory");
					return(R_NilValue);
					}

				for(j=0;j<mvl_vector_length(vec);j+=REWRITE_BUF_SIZE) {

					for(i=0;i+j<mvl_vector_length(vec) && i<REWRITE_BUF_SIZE;i++) {
						int err;
						if((err=mvl_validate_vector2(libraries[data_idx].ctx, mvl_vector_data_offset(vec)[j+i]))) {
							warning("Malformed string vector");
							strvec[i]=mvl_write_cached_string(libraries[idx].ctx, MVL_NA_STRING_LENGTH, MVL_NA_STRING);
							continue;
							}
						LIBMVL_VECTOR *vec2=get_mvl_vector(data_idx, mvl_vector_data_offset(vec)[j+i]);
						char *ch=(char *)mvl_vector_data_uint8(vec2);
						long long len=mvl_vector_length(vec2);

						if(mvl_string_is_na(ch, len)) {
							strvec[i]=mvl_write_cached_string(libraries[idx].ctx, MVL_NA_STRING_LENGTH, MVL_NA_STRING);
							continue;
							}

						strvec[i]=mvl_find_list_entry(cache, len, ch);
						if(strvec[i]!=LIBMVL_NULL_OFFSET)continue;

						strvec[i]=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, len, ch, 0);
						mvl_add_list_entry(cache, len, ch, strvec[i]);
						}
					i=(j+REWRITE_BUF_SIZE)>=mvl_vector_length(vec) ? mvl_vector_length(vec)-j : REWRITE_BUF_SIZE;
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_PACKED_LIST64, offset, vec_idx, i, strvec);
					vec_idx+=i;
					}

				free(strvec);
				#undef REWRITE_BUF_SIZE
				break;
			case LIBMVL_VECTOR_ENUM_STRING_UINT8: 
			case LIBMVL_VECTOR_ENUM_STRING_UINT16: 
			case LIBMVL_VECTOR_ENUM_STRING_UINT32: 
			case 10004: {
				#define REWRITE_BUF_SIZE (1024*1024)
				
				#define REWRITE_VEC(type_in, data_in, type_out, data_out) \
				LIBMVL_VECTOR *levels; \
				LIBMVL_OFFSET64 levels_offset, nlevels; \
				int err; \
				\
				if(mvl_vector_type(vec)!=type_in) { \
					if(cache!=NULL)mvl_free_named_list(cache); \
					free(code_map); \
					error("Internal error: vector types do not match %d vs %d", mvl_vector_type(vec), type_in); \
					} \
				levels_offset=mvl_vector_enum_levels(vec); \
				if(levels_offset==0) { \
					if(cache!=NULL)mvl_free_named_list(cache); \
					free(code_map); \
					error("Enum has no levels vector"); \
					} \
				\
				if((err=mvl_validate_vector_type(levels_offset, \
				                                 LIBMVL_PACKED_LIST64, \
				                                 MVL_CONTEXT_DATA(libraries[data_idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx)))!=0) { \
					if(cache!=NULL)mvl_free_named_list(cache); \
					free(code_map); \
					error("Invalid enum levels vector"); \
					} \
				\
				unsigned char *levels_data=(unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx); \
				\
				LIBMVL_OFFSET64 nentries=mvl_vector_nentries(vec); \
				levels=(LIBMVL_VECTOR *)(levels_data+levels_offset); \
				nlevels=mvl_vector_nentries(levels); \
				\
				data_out *buf=calloc(REWRITE_BUF_SIZE, sizeof(*buf)); \
				data_in code; \
				data_in *codes=(data_in *)mvl_vector_data_uint8(vec); \
				\
				if(buf==NULL) { \
					UNPROTECT(1); \
					if(cache!=NULL)mvl_free_named_list(cache); \
					free(code_map); \
					error("Out of memory"); \
					return(R_NilValue); \
					} \
				\
				data_out *local_code_map=(data_out *)code_map; \
				if(nlevels>cache->free) { \
					UNPROTECT(1); \
					LIBMVL_OFFSET64 cfree=cache->free; \
					if(cache!=NULL)mvl_free_named_list(cache); \
					free(code_map); \
					error("Duplicate levels: nlevels=%llu vs %llu", nlevels, cfree); \
					return(R_NilValue); \
					} \
				for(j=0;j<nlevels;j++) { \
					char *ch=(char *)mvl_packed_list_get_entry(levels, levels_data, j); \
					long long len=mvl_packed_list_get_entry_bytelength(levels, j); \
					\
					local_code_map[j]=mvl_find_list_entry(cache, len, ch); \
					} \
				\
				for(j=0;j<nentries;j+=REWRITE_BUF_SIZE) { \
					\
					for(i=0;i+j<nentries && i<REWRITE_BUF_SIZE;i++) { \
						code=codes[j+i]; \
						if(!code) { \
							buf[i]=0; \
							continue; \
							} \
						if(code>nlevels) { \
							warning("Code %llu larger than nlevels=%llu", (LIBMVL_OFFSET64)code, nlevels); \
							buf[i]=0; \
							continue; \
							} \
						\
						buf[i]=local_code_map[code-1]; \
						} \
					i=(j+REWRITE_BUF_SIZE)>=nentries ? nentries-j : REWRITE_BUF_SIZE; \
					mvl_rewrite_vector(libraries[idx].ctx, type_out, offset, vec_idx, i, buf); \
					vec_idx+=i; \
					} \
				free(buf);

				#define REWRITE_LIST64(type_out, data_out) \
				\
				unsigned char *list_data=(unsigned char *)MVL_CONTEXT_DATA(libraries[data_idx].ctx); \
				\
				data_out *buf=calloc(REWRITE_BUF_SIZE, sizeof(*buf)); \
				\
				if(buf==NULL) { \
					UNPROTECT(1); \
					if(cache!=NULL)mvl_free_named_list(cache); \
					free(code_map); \
					error("Out of memory"); \
					return(R_NilValue); \
					} \
				LIBMVL_OFFSET64 nentries=mvl_vector_nentries(vec); \
				\
				for(j=0;j<nentries;j+=REWRITE_BUF_SIZE) { \
					\
					for(i=0;i+j<nentries && i<REWRITE_BUF_SIZE;i++) { \
						char *ch=(char *)mvl_packed_list_get_entry(vec, list_data, i+j); \
						long long len=mvl_packed_list_get_entry_bytelength(vec, i+j); \
						if(mvl_string_is_na(ch,len)) { \
							buf[i]=0; \
							} else { \
							buf[i]=mvl_find_list_entry(cache, len, ch); \
							} \
						} \
					i=(j+REWRITE_BUF_SIZE)>=nentries ? nentries-j : REWRITE_BUF_SIZE; \
					mvl_rewrite_vector(libraries[idx].ctx, type_out, offset, vec_idx, i, buf); \
					vec_idx+=i; \
					} \
				free(buf);
				
				
				switch(mvl_vector_type(vec)) {
					case LIBMVL_PACKED_LIST64:
						switch(enum_type) {
							case LIBMVL_VECTOR_ENUM_STRING_UINT8: {
								REWRITE_LIST64(LIBMVL_VECTOR_ENUM_STRING_UINT8, unsigned char)
								break;
								}
							case LIBMVL_VECTOR_ENUM_STRING_UINT16: {
								REWRITE_LIST64(LIBMVL_VECTOR_ENUM_STRING_UINT16, unsigned short)
								break;
								}
							case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
								REWRITE_LIST64(LIBMVL_VECTOR_ENUM_STRING_UINT32, unsigned int)
								break;
								}
							default:
								error("Internal error: unknown enum type %d", enum_type);
								break;
							}
						break;						
					case LIBMVL_VECTOR_ENUM_STRING_UINT8:
						switch(enum_type) {
							case LIBMVL_VECTOR_ENUM_STRING_UINT8: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT8, unsigned char, LIBMVL_VECTOR_ENUM_STRING_UINT8, unsigned char)
								break;
								}
							case LIBMVL_VECTOR_ENUM_STRING_UINT16: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT8, unsigned char, LIBMVL_VECTOR_ENUM_STRING_UINT16, unsigned short)
								break;
								}
							case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT8, unsigned char, LIBMVL_VECTOR_ENUM_STRING_UINT32, unsigned int)
								break;
								}
							default:
								error("Internal error: unknown enum type %d", enum_type);
								break;
							}
						break;
					case LIBMVL_VECTOR_ENUM_STRING_UINT16:
						switch(enum_type) {
							case LIBMVL_VECTOR_ENUM_STRING_UINT8: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT16, unsigned short, LIBMVL_VECTOR_ENUM_STRING_UINT8, unsigned char)
								break;
								}
							case LIBMVL_VECTOR_ENUM_STRING_UINT16: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT16, unsigned short, LIBMVL_VECTOR_ENUM_STRING_UINT16, unsigned short)
								break;
								}
							case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT16, unsigned short, LIBMVL_VECTOR_ENUM_STRING_UINT32, unsigned int)
								break;
								}
							default:
								error("Internal error: unknown enum type %d", enum_type);
								break;
							}
						break;
					case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
						switch(enum_type) {
							case LIBMVL_VECTOR_ENUM_STRING_UINT8: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT32, unsigned int, LIBMVL_VECTOR_ENUM_STRING_UINT8, unsigned char)
								break;
								}
							case LIBMVL_VECTOR_ENUM_STRING_UINT16: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT32, unsigned int, LIBMVL_VECTOR_ENUM_STRING_UINT16, unsigned short)
								break;
								}
							case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
								REWRITE_VEC(LIBMVL_VECTOR_ENUM_STRING_UINT32, unsigned int, LIBMVL_VECTOR_ENUM_STRING_UINT32, unsigned int)
								break;
								}
							default:
								error("Internal error: unknown enum type %d", enum_type);
								break;
							}
						break;
						}
					default:
						error("Unsupported fuse of MVL_OBJECT into string enum");
						break;						
					}

				#undef REWRITE_VEC
				#undef REWRITE_LIST64
				#undef REWRITE_BUF_SIZE
				break;
				}
				
			default:
				break;
			}
		/* TODO */
		UNPROTECT(1);
		continue;
		}
	
	switch(type) {
		case LIBMVL_VECTOR_UINT8:
			switch(TYPEOF(data)) {
				case RAWSXP:
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, offset, vec_idx, xlength(data), RAW(data));
					break;
				case LGLSXP:
					pc=malloc(xlength(data));
					if(pc==NULL) {
						error("Out of memory");
						return(R_NilValue);
						}
					int *ld=LOGICAL(data);
					for(i=0;i<xlength(data);i++) {
						pc[i]=ld[i]==NA_LOGICAL ? 255 : ld[i];
						}
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, offset, vec_idx, xlength(data), pc);
					free(pc);
					break;
				default:
					error("Cannot convert data with type=%d to raw vector", TYPEOF(data));
					return(R_NilValue);
					break;
				}
			vec_idx+=xlength(data);
			break;
		case LIBMVL_VECTOR_INT32:
			switch(TYPEOF(data)) {
				case INTSXP:
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT32, offset, vec_idx, xlength(data), INTEGER(data));
					vec_idx+=xlength(data);
					break;
				case RAWSXP:
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT32, offset, vec_idx, xlength(data)/4, RAW(data));
					vec_idx+=xlength(data)/4;
					break;
				default:
					UNPROTECT(1);
					error("can only write raw and integer to INT32");
					return(R_NilValue);
				}
			break;
		case LIBMVL_VECTOR_INT64:
			switch(TYPEOF(data)) {
				case RAWSXP:
	//				Rprintf("Writing INT64 from RAW input length %lld output length %lld\n", xlength(data), xlength(data)/8);
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, vec_idx, xlength(data)/8, RAW(data));
					vec_idx+=xlength(data)/8;
					break;
				case REALSXP:
					if(Rf_inherits(data, "integer64")) {
						pd=REAL(data);
						idata=(long long *)pd;

						mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, vec_idx, xlength(data), idata);
						vec_idx+=xlength(data);
						} else {
						idata=calloc(xlength(data), sizeof(*idata));
						if(idata==NULL) {
							error("Out of memory");
							return(R_NilValue);
							}
						pd=REAL(data);
						for(i=0;i<xlength(data);i++)
							idata[i]=pd[i];

						mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, vec_idx, xlength(data), idata);
						vec_idx+=xlength(data);
						free(idata);
						}
					break;
				case INTSXP:
					idata=calloc(xlength(data), sizeof(*idata));
					if(idata==NULL) {
						error("Out of memory");
						return(R_NilValue);
						}
					pi=INTEGER(data);
					for(i=0;i<xlength(data);i++)
						idata[i]=pi[i];

					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, vec_idx, xlength(data), idata);
					vec_idx+=xlength(data);
					free(idata);
					break;
				default:
					UNPROTECT(1);
					error("can only write raw, double and integer to INT64");
					return(R_NilValue);
				}
			break;
		case LIBMVL_VECTOR_FLOAT:
			fdata=calloc(xlength(data), sizeof(*fdata));
			if(fdata==NULL) {
				UNPROTECT(1);
				error("Out of memory");
				return(R_NilValue);
				}
			pd=REAL(data);
			for(i=0;i<xlength(data);i++)
				fdata[i]=pd[i];
			mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_FLOAT, offset, vec_idx, xlength(data), fdata);
			vec_idx+=xlength(data);
			free(fdata);
			break;
		case LIBMVL_VECTOR_DOUBLE:
			switch(TYPEOF(data)) {
				case REALSXP:
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_DOUBLE, offset, vec_idx, xlength(data), REAL(data));
					vec_idx+=xlength(data);
					break;
				case INTSXP: {
					LIBMVL_OFFSET64 NN=xlength(data);
					double *pdata=calloc(NN, sizeof(*pdata));
					if(pdata==NULL) {
						UNPROTECT(1);
						error("Out of memory");
						return(R_NilValue);
						}
					pi=INTEGER(data);
					for(i=0;i<NN;i++)
						if(pi[i]==NA_INTEGER)
							pdata[i]=NAN;
							else
							pdata[i]=pi[i];
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_DOUBLE, offset, vec_idx, NN, pdata);
					vec_idx+=NN;
					free(pdata);
					break;
					}
				default:
					UNPROTECT(1);
					error("LIBMVL_VECTOR_DOUBLE type is not compatible with R vector of type %d", TYPEOF(data));
					return(R_NilValue);			
				}
			break;
		case LIBMVL_VECTOR_OFFSET64:
			mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_OFFSET64, offset, vec_idx, xlength(data), REAL(data));
			vec_idx+=xlength(data);
			break;
		case 10000: {
			#define REWRITE_BUF_SIZE (1024*1024)
			
			strvec=calloc(REWRITE_BUF_SIZE, sizeof(*strvec));
			if(strvec==NULL) {
				error("Out of memory");
				return(R_NilValue);
				}
			
			LIBMVL_OFFSET64 char_buf_free=0, char_buf_size=REWRITE_BUF_SIZE;

			unsigned char *char_buf=calloc(char_buf_size, sizeof(*char_buf));
			if(char_buf==NULL) {
				free(strvec);
				error("Out of memory");
				return(R_NilValue);				
				}

			LIBMVL_OFFSET64 char_buf_start=char_idx;
			
			/* TODO: it would be nice to bounce strings against internal buffer to reduce frequency of rewrite() calls */
			for(j=0;j<xlength(data);j+=REWRITE_BUF_SIZE) {
				for(i=0;i+j<xlength(data) && i<REWRITE_BUF_SIZE;i++) {
					sch=STRING_ELT(data, i+j);
					LIBMVL_OFFSET64 len;
					if(sch==NA_STRING) {
						ch=MVL_NA_STRING;
						len=MVL_NA_STRING_LENGTH;
						} else {
						ch=CHAR(sch);
						len=xlength(sch);
						}
					
					if(len+char_buf_free>char_buf_size) {
						if(char_buf_free>0)mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_buf_start, char_buf_free, char_buf);
						char_buf_start=char_idx;
						char_buf_free=0;
						}

					if(len>char_buf_size) {			
						mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_idx, len, ch);
						char_buf_start+=len;
						} else {
						memcpy(&(char_buf[char_buf_free]), ch, len);
						char_buf_free+=len;
						}
					//Rprintf("str %s %d %ld\n", ch, m, char_idx);
					strvec[i]=char_offset+char_idx+len;
					char_idx+=len;
					}
				i=j+REWRITE_BUF_SIZE>=xlength(data) ? xlength(data)-j : REWRITE_BUF_SIZE;
				mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_PACKED_LIST64, offset, vec_idx, i, strvec);
				vec_idx+=i;
				}
			if(char_buf_free>0) {
				mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_UINT8, char_offset-sizeof(LIBMVL_VECTOR_HEADER), char_buf_start, char_buf_free, char_buf);
				char_buf_start=char_idx;
				char_buf_free=0;				
				}
			#undef REWRITE_BUF_SIZE
			free(strvec);
			free(char_buf);
			break;
			}
// 		case 10001:
// 			if(length(data)!=1) {
// 				error("data has to be length 1 string vector");
// 				return(R_NilValue);
// 				}
// 			SXP v0=STRING_ELT(data, 0)
// 			ch=CHAR(v0);
// 			offset=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, xlength(v0), ch, *moffset);
// 			break;

		case 10002: /* integer64 type support */
			switch(TYPEOF(data)) {
				case RAWSXP:
	//				Rprintf("Writing INT64 from RAW input length %lld output length %lld\n", xlength(data), xlength(data)/8);
					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, vec_idx, xlength(data)/8, RAW(data));
					vec_idx+=xlength(data)/8;
					break;
				case INTSXP:
					idata=calloc(xlength(data), sizeof(*idata));
					if(idata==NULL) {
						error("Out of memory");
						return(R_NilValue);
						}
					pi=INTEGER(data);
					for(i=0;i<xlength(data);i++)
						idata[i]=pi[i];

					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, vec_idx, xlength(data), idata);
					vec_idx+=xlength(data);
					free(idata);
					break;
				case REALSXP: /* We interpret double as containing raw int64 data */
					pd=REAL(data);
					idata=(long long *)pd;

					mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, vec_idx, xlength(data), idata);
					vec_idx+=xlength(data);
					break;
				default:
					UNPROTECT(1);
					error("can only write double, integer and raw to INT64 type 10002");
					return(R_NilValue);
				}
			break;
		case 10003:
			//Rprintf("s# %ld %ld\n", vec_idx, char_idx);

			#define REWRITE_BUF_SIZE (1024*1024)

			strvec=calloc(REWRITE_BUF_SIZE, sizeof(*strvec));
			if(strvec==NULL) {
				UNPROTECT(1);
				error("Out of memory");
				return(R_NilValue);
				}

			for(j=0;j<xlength(data);j+=REWRITE_BUF_SIZE) {

				for(i=0;i+j<xlength(data) && i<REWRITE_BUF_SIZE;i++) {
					sch=STRING_ELT(data, i+j);

					if(sch==NA_STRING) {
						strvec[i]=mvl_write_cached_string(libraries[idx].ctx, MVL_NA_STRING_LENGTH, MVL_NA_STRING);
						continue;
						}
					char *ch=(char *)CHAR(sch);
					long long len=xlength(sch);

					strvec[i]=mvl_find_list_entry(cache, len, ch);
					if(strvec[i]!=LIBMVL_NULL_OFFSET)continue;

					strvec[i]=mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_CSTRING, len, ch, 0);
					mvl_add_list_entry(cache, len, ch, strvec[i]);
					}
				i=(j+REWRITE_BUF_SIZE)>=xlength(data) ? xlength(data)-j : REWRITE_BUF_SIZE;
				mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_PACKED_LIST64, offset, vec_idx, i, strvec);
				vec_idx+=i;
				}

			free(strvec);
			#undef REWRITE_BUF_SIZE
			break;
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
		case LIBMVL_VECTOR_ENUM_STRING_UINT32:
		case 10004: {
			if(TYPEOF(data)!=STRSXP) {
				UNPROTECT(1);
				if(cache!=NULL)mvl_free_named_list(cache);
				free(code_map);
				error("Cannot fuse non-string R object of type %d into enum string", TYPEOF(data));
				return(R_NilValue);
				}
			
			#define REWRITE_BUF_SIZE (1024*1024)
			#define REWRITE_STRSXP(type_out, data_out) \
			\
			data_out *buf=calloc(REWRITE_BUF_SIZE, sizeof(*buf)); \
			\
			if(buf==NULL) { \
				UNPROTECT(1); \
				if(cache!=NULL)mvl_free_named_list(cache); \
				free(code_map); \
				error("Out of memory"); \
				return(R_NilValue); \
				} \
			LIBMVL_OFFSET64 nentries=xlength(data); \
			\
			for(j=0;j<nentries;j+=REWRITE_BUF_SIZE) { \
				\
				for(i=0;i+j<nentries && i<REWRITE_BUF_SIZE;i++) { \
					sch=STRING_ELT(data, i+j); \
					if(sch==NA_STRING) { \
						buf[i]=0; \
						} else { \
						char *ch=(char *)CHAR(sch); \
						long long len=xlength(sch); \
						buf[i]=mvl_find_list_entry(cache, len, ch); \
						} \
					} \
				i=(j+REWRITE_BUF_SIZE)>=nentries ? nentries-j : REWRITE_BUF_SIZE; \
				mvl_rewrite_vector(libraries[idx].ctx, type_out, offset, vec_idx, i, buf); \
				vec_idx+=i; \
				} \
			free(buf);

			switch(enum_type) {
				case LIBMVL_VECTOR_ENUM_STRING_UINT8: {
					REWRITE_STRSXP(LIBMVL_VECTOR_ENUM_STRING_UINT8, unsigned char)
					break;
					}
				case LIBMVL_VECTOR_ENUM_STRING_UINT16: {
					REWRITE_STRSXP(LIBMVL_VECTOR_ENUM_STRING_UINT16, unsigned short)
					break;
					}
				case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
					REWRITE_STRSXP(LIBMVL_VECTOR_ENUM_STRING_UINT32, unsigned int)
					break;
					}
				default:
					error("Internal error: unknown enum type %d", enum_type);
					break;
				}

			#undef REWRITE_STRSXP
			#undef REWRITE_BUF_SIZE
			
			break;
			}
		default:
			UNPROTECT(1);
			if(cache!=NULL)mvl_free_named_list(cache);
			error("write_vector: unknown type %d", type);
			return(R_NilValue);
		}
	UNPROTECT(1);
	}

if(vec_idx>total_length) {
	error("Internal error: vec_idx=%llu > total_length=%lld", vec_idx, total_length);	
	}
	
if(char_idx>char_total_length) {
	error("Internal error: char_idx=%llu > char_total_length=%lld", char_idx, char_total_length);
	}

free(code_map);
if(cache!=NULL)mvl_free_named_list(cache);

ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);
return(ans);
}

SEXP indexed_copy_vector(SEXP idx0, SEXP mvl_object, SEXP indices, SEXP metadata_offset)
{
LIBMVL_OFFSET64 *v_idx;
LIBMVL_OFFSET64 offset, data_offset, N_idx;
double *doffset=(double *)&offset;
int idx, data_idx;

double dmoffset;
LIBMVL_OFFSET64 *moffset=(LIBMVL_OFFSET64 *)&dmoffset;

LIBMVL_VECTOR *vec;

SEXP ans, class;

if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("fused_write_vector first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}
		
if(length(metadata_offset)<1) {
	*moffset=0;
	} else {
	if(length(metadata_offset)!=1 || TYPEOF(metadata_offset)!=REALSXP) {
		error("Invalid metadata offset");
		}
	dmoffset=REAL(metadata_offset)[0];
	}
	
if(TYPEOF(mvl_object)!=VECSXP) {
	error("Not a valid MVL object");
	return(R_NilValue);	
	}
	
decode_mvl_object(mvl_object, &data_idx, &data_offset);
vec=get_mvl_vector(data_idx, data_offset);

if(vec==NULL) {
	error("Not a valid MVL object (2)");
	return(R_NilValue);	
	}

	
if(get_indices(indices, vec, &N_idx, &v_idx)) {
	error("Invalid indices");
	return(R_NilValue);
	}

if(mvl_vector_type(vec)==LIBMVL_VECTOR_OFFSET64) {
	error("Unsupported indexing into OFFSET64 vector");
	return(R_NilValue);
	}
	
	
libraries[idx].modified=1;

offset=mvl_indexed_copy_vector(libraries[idx].ctx, N_idx, v_idx, vec, MVL_CONTEXT_DATA(libraries[data_idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx), *moffset, 1024*1024*16);
	
free(v_idx);

ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);

return(ans);
}

SEXP order_vectors(SEXP data_list, SEXP indices, SEXP s_sort_function)
{
int data_idx, sort_function;
LIBMVL_OFFSET64 data_offset;

double *pd;
int *pi, err;

void **vec_data;
LIBMVL_VECTOR **vectors, *vec;
LIBMVL_OFFSET64 *v_idx, *vec_data_size;
LIBMVL_OFFSET64 N;
LIBMVL_OFFSET64 vector_length;

SEXP ans;
	
if(TYPEOF(data_list)!=VECSXP) {
	error("order_vectors first argument must be a list of data to sort");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	return(indices);
	}
	
if(TYPEOF(indices)!=NILSXP && xlength(indices)<1) {
	return(indices);
	}
	
if(TYPEOF(s_sort_function)!=INTSXP || xlength(s_sort_function)!=1) {
	error("Invalid sort function");
	return(R_NilValue);
	}

sort_function=INTEGER(s_sort_function)[0];
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vec_data_size=calloc(xlength(data_list), sizeof(*vec_data_size));
vectors=calloc(xlength(data_list), sizeof(*vectors));
if(vec_data==NULL || vectors==NULL || vec_data_size==NULL) {
	free(vec_data);
	free(vec_data_size);
	free(vectors);
	error("Not enough memory");
	return(R_NilValue);
	}

vector_length=0;
for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vec_data_size);
		free(vectors);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
		
	if(k==0) { 
		vector_length=mvl_vector_nentries(vectors[k]);
		} else {
		if(vector_length!=mvl_vector_nentries(vectors[k])) {
			LIBMVL_OFFSET64 vklen=mvl_vector_length(vectors[k]);
			free(vec_data);
			free(vec_data_size);
			free(vectors);
			error("Mismatched length %llu (expected %llu) for vector %llu", vklen, vector_length, k);
			return(R_NilValue);
			}
		}
		
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data_size[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	}
	
switch(TYPEOF(indices)) {
	case VECSXP:
		decode_mvl_object(indices, &data_idx, &data_offset);
		vec=get_mvl_vector(data_idx, data_offset);
		
		if(vec==NULL) {
			free(vec_data);
			free(vec_data_size);
			free(vectors);
			error("Invalid MVL object or R vector passed as indices");
			return(R_NilValue);
			}
		N=mvl_vector_length(vec);
		v_idx=calloc(N, sizeof(*v_idx));
		if(v_idx==NULL) {
			free(vec_data);
			free(vec_data_size);
			free(vectors);
			error("Not enough memory");
			return(R_NilValue);
			}
		
		switch(mvl_vector_type(vec)) {
			case LIBMVL_VECTOR_OFFSET64:
				memcpy(v_idx, mvl_vector_data_offset(vec), N*sizeof(*v_idx));
				break;
			case LIBMVL_VECTOR_INT32:
				for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=mvl_vector_data_int32(vec)[m];
				break;
			case LIBMVL_VECTOR_INT64:
				for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=mvl_vector_data_int64(vec)[m];
				break;
			case LIBMVL_VECTOR_DOUBLE:
				for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=mvl_vector_data_double(vec)[m];
				break;
			case LIBMVL_VECTOR_FLOAT:
				for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=mvl_vector_data_float(vec)[m];
				break;
			default:
				free(vec_data);
				free(vec_data_size);
				free(vectors);
				free(v_idx);
				error("Cannot interpret MVL object as indices");
				return(R_NilValue);
				break;
			}
		break;
	case REALSXP:
		N=xlength(indices);
		v_idx=calloc(N, sizeof(*v_idx));
		if(v_idx==NULL) {
			free(vec_data);
			free(vec_data_size);
			free(vectors);
			error("Not enough memory");
			return(R_NilValue);
			}
		pd=REAL(indices);
		for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=pd[m]-1;
		break;
	case INTSXP:
		N=xlength(indices);
		v_idx=calloc(N, sizeof(*v_idx));
		if(v_idx==NULL) {
			free(vec_data);
			free(vec_data_size);
			free(vectors);
			error("Not enough memory");
			return(R_NilValue);
			}
		pi=INTEGER(indices);
		for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=pi[m]-1;
		break;
	case NILSXP:
		N=mvl_vector_length(vectors[0]);
		if(mvl_vector_type(vectors[0])==LIBMVL_PACKED_LIST64)N--;
		v_idx=calloc(N, sizeof(*v_idx));
		if(v_idx==NULL) {
			free(vec_data);
			free(vec_data_size);
			free(vectors);
			error("Not enough memory");
			return(R_NilValue);
			}
		for(LIBMVL_OFFSET64 m=0;m<N;m++)v_idx[m]=m;
		break;
	default:
		free(vec_data);
		free(vec_data_size);
		free(vectors);
		error("Cannot interpret R object as index");
		return(R_NilValue);		
	}
	
for(LIBMVL_OFFSET64 m=0;m<N;m++) {
	if(v_idx[m]>=vector_length) {
		LIBMVL_OFFSET64 vidxm=v_idx[m]+1;
		free(v_idx);
		free(vec_data);
		free(vec_data_size);
		free(vectors);
		error("Index %llu larger than vector length (%llu vs %llu)", m+1, vidxm, vector_length);
		return(R_NilValue);				
		}
	}
	
for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	if(mvl_vector_type(vectors[k])!=LIBMVL_PACKED_LIST64)continue;
	
	
	for(LIBMVL_OFFSET64 m=0;m<N;m++) {
		if(mvl_packed_list_validate_entry(vectors[k], vec_data[k], vec_data_size[k], v_idx[m])!=0) {
			free(v_idx);
			free(vec_data);
			free(vec_data_size);
			free(vectors);
			error("Invalid entry %llu in string vector %llu", m+1, k+1);
			return(R_NilValue);				
			}
		}
	}
	
if((err=mvl_sort_indices(N, v_idx, xlength(data_list), vectors, vec_data, sort_function))!=0) {
	free(vec_data);
	free(vec_data_size);
	free(vectors);
	free(v_idx);
	error("Error sorting indices, error code %d", err);
	return(R_NilValue);		
	}
ans=PROTECT(allocVector(REALSXP, N));
pd=REAL(ans);
for(LIBMVL_OFFSET64 m=0;m<N;m++)pd[m]=v_idx[m]+1;
UNPROTECT(1);
free(vec_data);
free(vec_data_size);
free(vectors);
free(v_idx);
return(ans);	
}

SEXP hash_vectors(SEXP data_list, SEXP indices)
{
int data_idx;
LIBMVL_OFFSET64 data_offset;

double *pd;
LIBMVL_OFFSET64 *po;
int err;

void **vec_data;
LIBMVL_VECTOR **vectors;
LIBMVL_OFFSET64 *v_idx, *vec_data_length;
LIBMVL_OFFSET64 N;

SEXP ans;
	
if(TYPEOF(data_list)!=VECSXP) {
	error("hash_vectors first argument must be a list of data to sort");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	return(indices);
	}
	
if(TYPEOF(indices)!=NILSXP && xlength(indices)<1) {
	return(indices);
	}
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vec_data_length=calloc(xlength(data_list), sizeof(*vec_data_length));
vectors=calloc(xlength(data_list), sizeof(*vectors));
if(vec_data==NULL || vectors==NULL || vec_data_length==NULL) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	error("Not enough memory");
	return(R_NilValue);
	}

for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vec_data_length);
		free(vectors);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data_length[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	}
	
if(get_indices(indices, vectors[0], &N, &v_idx)) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	return(R_NilValue);		
	}
	
ans=PROTECT(allocVector(REALSXP, N));
pd=REAL(ans);
if((err=mvl_hash_indices(N, v_idx, (LIBMVL_OFFSET64 *)pd, xlength(data_list), vectors, vec_data, vec_data_length, LIBMVL_COMPLETE_HASH))!=0) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	free(v_idx);
	UNPROTECT(1);
	error("Error hashing indices, code %d", err);
	return(R_NilValue);		
	}
po=(LIBMVL_OFFSET64 *)pd;
for(LIBMVL_OFFSET64 m=0;m<N;m++)po[m]=(po[m] & ((1LLU<<52)-1)) | (1023LLU<<52);
UNPROTECT(1);
free(vec_data);
free(vec_data_length);
free(vectors);
free(v_idx);
return(ans);	
}

#define N_BLOCK (1024*1024)

SEXP write_hash_vectors(SEXP idx0, SEXP data_list)
{
int data_idx, idx;
LIBMVL_OFFSET64 data_offset;

int err;

void **vec_data;
LIBMVL_VECTOR **vectors;
LIBMVL_OFFSET64 *v_idx, *hash, * vec_data_length;
LIBMVL_OFFSET64 N, offset;
double *doffset=(double *)&offset;

SEXP ans, class;
	
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("fused_write_vector first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}

if(TYPEOF(data_list)!=VECSXP) {
	error("write_hash_vectors first argument must be a list of data to sort");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	error("No hashes to compute");
	return(R_NilValue);
	}
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vec_data_length=calloc(xlength(data_list), sizeof(*vec_data_length));
vectors=calloc(xlength(data_list), sizeof(*vectors));
v_idx=calloc(N_BLOCK, sizeof(*v_idx));
hash=calloc(N_BLOCK, sizeof(*v_idx));
if(vec_data==NULL || vec_data_length==NULL || vectors==NULL || v_idx==NULL || hash==NULL) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	free(v_idx);
	free(hash);
	error("Not enough memory");
	return(R_NilValue);
	}

for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vec_data_length);
		free(vectors);
		free(v_idx);
		free(hash);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
		
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data_length[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	}

N=mvl_vector_nentries(vectors[0]);

offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, N, 0, NULL, LIBMVL_NO_METADATA);
	
for(LIBMVL_OFFSET64 k=0;k<N;k+=N_BLOCK) {
	int count=N_BLOCK;
	if(k+count>mvl_vector_length(vectors[0]))count=N-k;
	for(int i=0;i<count;i++) {
		v_idx[i]=k+i;
		}
	if((err=mvl_hash_indices(count, v_idx, hash, xlength(data_list), vectors, vec_data, vec_data_length, LIBMVL_COMPLETE_HASH))!=0) {
		free(vec_data);
		free(vec_data_length);
		free(vectors);
		free(v_idx);
		free(hash);
		error("Error hashing indices, code %d", err);
		return(R_NilValue);		
		}
	mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, k, count, hash);
	}
	
free(vec_data);
free(vec_data_length);
free(vectors);
free(v_idx);
free(hash);

ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);

return(ans);	
}


SEXP write_groups(SEXP idx0, SEXP data_list)
{
int data_idx, idx, first_count;
LIBMVL_OFFSET64 data_offset;

int err;

void **vec_data;
LIBMVL_VECTOR **vectors;
LIBMVL_OFFSET64 *v_idx, *hash, *count, *vec_data_length;
LIBMVL_OFFSET64 N, offset;
double *doffset=(double *)&offset;
long long *first, *prev;

LIBMVL_NAMED_LIST *L;

SEXP ans, class;
	
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("write_groups first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}

if(TYPEOF(data_list)!=VECSXP) {
	error("write_groups first argument must be a list of data to sort");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	error("No hashes to compute");
	return(R_NilValue);
	}
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vec_data_length=calloc(xlength(data_list), sizeof(*vec_data_length));
vectors=calloc(xlength(data_list), sizeof(*vectors));
v_idx=calloc(N_BLOCK, sizeof(*v_idx));
hash=calloc(N_BLOCK, sizeof(*v_idx));
count=calloc(N_BLOCK, sizeof(*count));
first=calloc(N_BLOCK, sizeof(*first));
prev=calloc(N_BLOCK, sizeof(*prev));
if(vec_data==NULL || vec_data_length==NULL || vectors==NULL || v_idx==NULL || hash==NULL || first==NULL || prev==NULL || count==NULL) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	free(v_idx);
	free(hash);
	free(first);
	free(prev);
	free(count);
	error("Not enough memory");
	return(R_NilValue);
	}

for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vec_data_length);
		free(vectors);
		free(v_idx);
		free(hash);
		free(first);
		free(prev);
		free(count);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
		
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data_length[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	}

N=mvl_vector_length(vectors[0]);
if(mvl_vector_type(vectors[0])==LIBMVL_PACKED_LIST64)N--;

offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, N, 0, NULL, LIBMVL_NO_METADATA);

for(int i=0;i<N_BLOCK;i++) {
	first[i]=-1;
	count[i]=0;
	}
	
for(LIBMVL_OFFSET64 k=0;k<N;k+=N_BLOCK) {
	int bcount=N_BLOCK;
	if(k+bcount>N)bcount=N-k;
	for(int i=0;i<bcount;i++) {
		v_idx[i]=k+i;
		}
	if((err=mvl_hash_indices(bcount, v_idx, hash, xlength(data_list), vectors, vec_data, vec_data_length, LIBMVL_COMPLETE_HASH))!=0) {
		free(vec_data);
		free(vec_data_length);
		free(vectors);
		free(v_idx);
		free(hash);
		free(first);
		free(prev);
		free(count);
		error("Error hashing indices, code %d", err);
		return(R_NilValue);		
		}
	for(unsigned i=0;i<bcount;i++) {
		unsigned j=hash[i] & (N_BLOCK-1);
		count[j]++;
		if(first[j]<0) {
			first[j]=k+i;
			prev[i]=-1;
			} else {
			prev[i]=first[j]+1;
			first[j]=k+i;
			}
		}
		
	mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, k, bcount, prev);
	}
	

first_count=0;
for(int i=0;i<N_BLOCK;i++) {
	if(first[i]<0)continue;
	prev[first_count]=first[i]+1;
	v_idx[first_count]=i;
	if(first_count<i)
		count[first_count]=count[i];
	first_count++;
	}
	
L=mvl_create_named_list(2);
mvl_add_list_entry(L, -1, "first", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, first_count, prev, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "mark", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, first_count, v_idx, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "count", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, first_count, count, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "prev", offset);

offset=mvl_write_named_list(libraries[idx].ctx, L);
mvl_free_named_list(L);

free(vec_data);
free(vec_data_length);
free(vectors);
free(v_idx);
free(hash);
free(first);
free(prev);
free(count);

ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);

return(ans);	
}

SEXP write_spatial_groups1(SEXP idx0, SEXP data_list, SEXP sbits)
{
int data_idx, idx;
LIBMVL_OFFSET64 data_offset;

void **vec_data;
LIBMVL_VECTOR **vectors;
LIBMVL_OFFSET64  *count;
double *values;
LIBMVL_OFFSET64 N, offset;
double *doffset=(double *)&offset;
long long *first, *prev;
int *hash, *bits;
LIBMVL_VEC_STATS *vstats;
unsigned block_length, block_bits;

LIBMVL_NAMED_LIST *L;

SEXP ans, class;
	
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("fused_write_vector first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}

if(TYPEOF(data_list)!=VECSXP) {
	error("write_spatial_groups1 first argument must be a list of data to sort");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	error("No hashes to compute");
	return(R_NilValue);
	}
	
if(xlength(data_list)!=xlength(sbits)) {
	error("Need to specify number of useful bits for each vector");
	return(R_NilValue);
	}
	
bits=INTEGER(sbits);
block_bits=0;
for(LIBMVL_OFFSET64 i=0; i< xlength(data_list);i++)block_bits+=bits[i];
if(block_bits>30) {
	error("Too many bits: %d total", block_bits);
	return(R_NilValue);
	}
block_length=1U<<block_bits;
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vectors=calloc(xlength(data_list), sizeof(*vectors));
vstats=calloc(xlength(data_list), sizeof(*vstats));
values=calloc(N_BLOCK, sizeof(*values));
hash=calloc(N_BLOCK, sizeof(*hash));
count=calloc(block_length, sizeof(*count));
first=calloc(block_length, sizeof(*first));
prev=calloc(N_BLOCK, sizeof(*prev));
if(vec_data==NULL || vectors==NULL || vstats==NULL || hash==NULL || first==NULL || prev==NULL || values==NULL) {
	free(vec_data);
	free(vectors);
	free(vstats);
	free(hash);
	free(first);
	free(prev);
	free(values);
	error("Not enough memory");
	return(R_NilValue);
	}

for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vectors);
		free(hash);
		free(first);
		free(prev);
		free(count);
		free(values);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	mvl_compute_vec_stats(vectors[k], &(vstats[k]));
	}

N=mvl_vector_length(vectors[0]);
for(LIBMVL_OFFSET64 k=1;k<xlength(data_list);k++) {
	if(mvl_vector_length(vectors[k])!=N) {
		free(vec_data);
		free(vectors);
		free(hash);
		free(first);
		free(prev);
		free(count);
		free(values);
		error("All MVL vectors should be equal length");
		return(R_NilValue);
		}
	}

offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, N, 0, NULL, LIBMVL_NO_METADATA);

for(int i=0;i<block_length;i++) {
	first[i]=-1;
	count[i]=0;
	}
	
for(LIBMVL_OFFSET64 k=0;k<N;k+=N_BLOCK) {
	int bcount=N_BLOCK;
	if(k+bcount>N)bcount=N-k;
	
	memset(hash, 0, sizeof(*hash)*bcount);
	
	for(LIBMVL_OFFSET64 m=0;m<xlength(data_list);m++) {
		mvl_normalize_vector(vectors[m], &(vstats[m]), k, k+bcount, values);
		int shift=bits[m];
		int mult=1<<shift;
		int mask=mult-1;
		for(int i=0;i<bcount;i++) {
			hash[i]=hash[i]<<shift | ((int)floor(values[i]*mult) & mask);
			}
		}
	
	for(unsigned i=0;i<bcount;i++) {
		unsigned j=hash[i] & (block_length-1);
		count[j]++;
		if(first[j]<0) {
			first[j]=k+i;
			prev[i]=-1;
			} else {
			prev[i]=first[j]+1;
			first[j]=k+i;
			}
		}
		
	mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, k, bcount, prev);
	}
	

// first_count=0;
// for(int i=0;i<block_length;i++) {
// 	if(first[i]<0)continue;
// 	first[first_count]=first[i]+1;
// 	v_idx[first_count]=i;
// 	if(first_count<i)
// 		count[first_count]=count[i];
// 	first_count++;
// 	}
	
L=mvl_create_named_list(2);
mvl_add_list_entry(L, -1, "first", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, block_length, first, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "count", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, block_length, count, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "bits", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT32, xlength(data_list), bits, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "vector_stats", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_DOUBLE, xlength(data_list)*sizeof(*vstats)/sizeof(double), vstats, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "prev", offset);

offset=mvl_write_named_list(libraries[idx].ctx, L);
mvl_free_named_list(L);

free(vec_data);
free(vectors);
free(hash);
free(first);
free(prev);
free(count);
free(values);

ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);

return(ans);	
}


SEXP write_spatial_groups(SEXP idx0, SEXP data_list, SEXP sbits)
{
int data_idx, idx;
LIBMVL_OFFSET64 data_offset;

void **vec_data;
LIBMVL_VECTOR **vectors;
LIBMVL_OFFSET64  *count, *hash, *first_hash, max_count;
double *values;
LIBMVL_OFFSET64 N, offset, first_idx_size, first_idx_free, N2;
double *doffset=(double *)&offset;
long long *first_idx, *prev, *first_idx_prev, *first;
int *bits;
LIBMVL_VEC_STATS *vstats;
unsigned block_length, block_bits;

LIBMVL_NAMED_LIST *L;

SEXP ans, class;
	
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("fused_write_vector first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}

if(TYPEOF(data_list)!=VECSXP) {
	error("write_spatial_groups first argument must be a list of data to sort");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	error("No hashes to compute");
	return(R_NilValue);
	}
	
if(xlength(data_list)!=xlength(sbits)) {
	error("Need to specify number of useful bits for each vector");
	return(R_NilValue);
	}
	
bits=INTEGER(sbits);
block_bits=0;
for(LIBMVL_OFFSET64 i=0; i< xlength(data_list);i++)block_bits+=bits[i];
if(block_bits>63) {
	error("Too many bits: %d total", block_bits);
	return(R_NilValue);
	}
	
if(block_bits>25)block_length=1U<<25;
	else
	block_length=1U<<block_bits;

first_idx_free=0;
first_idx_size=N_BLOCK;

first=calloc(first_idx_size, sizeof(*first_idx));
first_idx_prev=calloc(first_idx_size, sizeof(*first_idx_prev));
first_hash=calloc(first_idx_size, sizeof(*first_hash));
count=calloc(first_idx_size, sizeof(*count));
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vectors=calloc(xlength(data_list), sizeof(*vectors));
vstats=calloc(xlength(data_list), sizeof(*vstats));
values=calloc(N_BLOCK, sizeof(*values));
hash=calloc(N_BLOCK, sizeof(*hash));
first_idx=calloc(block_length, sizeof(*first));
prev=calloc(N_BLOCK, sizeof(*prev));
if(vec_data==NULL || vectors==NULL || vstats==NULL || hash==NULL || first==NULL || prev==NULL || values==NULL || first_idx==NULL || first_idx_prev==NULL || first_hash==NULL) {
	free(vec_data);
	free(vectors);
	free(vstats);
	free(hash);
	free(first);
	free(prev);
	free(values);
	free(first_idx);
	free(first_idx_prev);
	free(first_hash);
	error("Not enough memory");
	return(R_NilValue);
	}

for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vectors);
		free(hash);
		free(first);
		free(prev);
		free(count);
		free(values);
		free(first_idx);
		free(first_idx_prev);
		free(first_hash);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	mvl_compute_vec_stats(vectors[k], &(vstats[k]));
	}

N=mvl_vector_length(vectors[0]);
for(LIBMVL_OFFSET64 k=1;k<xlength(data_list);k++) {
	if(mvl_vector_length(vectors[k])!=N) {
		free(vec_data);
		free(vectors);
		free(hash);
		free(first);
		free(prev);
		free(count);
		free(values);
		free(first_idx);
		free(first_idx_prev);
		free(first_hash);
		error("All MVL vectors should be equal length");
		return(R_NilValue);
		}
	}

offset=mvl_start_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, N, 0, NULL, LIBMVL_NO_METADATA);

for(int i=0;i<block_length;i++) {
	first_idx[i]=-1;
	}
	
for(LIBMVL_OFFSET64 k=0;k<N;k+=N_BLOCK) {
	int bcount=N_BLOCK;
	if(k+bcount>N)bcount=N-k;
	
	memset(hash, 0, sizeof(*hash)*bcount);
	
	for(LIBMVL_OFFSET64 m=0;m<xlength(data_list);m++) {
		mvl_normalize_vector(vectors[m], &(vstats[m]), k, k+bcount, values);
		int shift=bits[m];
		int mult=1<<shift;
		int mask=mult-1;
		for(int i=0;i<bcount;i++) {
			int m0=floor(values[i]*mult)-mult;
			if(m0<0)m0=0;
			if(m0>mask)m0=mask;
			hash[i]=hash[i]<<shift | (m0);
			}
		}
	
	for(unsigned i=0;i<bcount;i++) {
		unsigned j=mvl_randomize_bits64(hash[i]) & (block_length-1);
		long long idx;
		idx=first_idx[j];
		while(idx>=0) {
			if(first_hash[idx]==hash[i])break;
			idx=first_idx_prev[idx];
			}
		if(idx<0) {
			idx=first_idx_free;
			if(first_idx_free>=first_idx_size) {
				first_idx_size=2*first_idx_size+256;
				LIBMVL_OFFSET64 *p;
				
				p=calloc(first_idx_size, sizeof(*p));
				if(p==NULL)goto cleanup1;
				memcpy(p, first_hash, first_idx_free*sizeof(*p));
				free(first_hash);
				first_hash=p;
				
				p=calloc(first_idx_size, sizeof(*p));
				if(p==NULL)goto cleanup1;
				memcpy(p, count, first_idx_free*sizeof(*p));
				free(count);
				count=p;

				p=calloc(first_idx_size, sizeof(*p));
				if(p==NULL)goto cleanup1;
				memcpy(p, first_idx_prev, first_idx_free*sizeof(*p));
				free(first_idx_prev);
				first_idx_prev=(long long *)p;
				
				p=calloc(first_idx_size, sizeof(*p));
				if(p==NULL)goto cleanup1;
				memcpy(p, first, first_idx_free*sizeof(*p));
				free(first);
				first=(long long *)p;
				}
			first_idx_free++;
			count[idx]=0;
			first_hash[idx]=hash[i];
			first_idx_prev[idx]=first_idx[j];
			first_idx[j]=idx;
			first[idx]=-1;
			}
			
		count[idx]++;
		
		
		if(first[idx]<0) {
			first[idx]=k+i+1;
			prev[i]=-1;
			} else {
			prev[i]=first[idx];
			first[idx]=k+i+1;
			}
		}
		
	mvl_rewrite_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, offset, k, bcount, prev);
	}
	

// first_count=0;
// for(int i=0;i<block_length;i++) {
// 	if(first[i]<0)continue;
// 	first[first_count]=first[i]+1;
// 	v_idx[first_count]=i;
// 	if(first_count<i)
// 		count[first_count]=count[i];
// 	first_count++;
// 	}
	
L=mvl_create_named_list(2);
mvl_add_list_entry(L, -1, "index_type", MVL_WVEC(libraries[idx].ctx, LIBMVL_VECTOR_INT32, MVL_SPATIAL_INDEX1));
mvl_add_list_entry(L, -1, "first", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, first_idx_free, first, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "count", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, first_idx_free, count, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "mark", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, first_idx_free, first_hash, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "bits", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT32, xlength(data_list), bits, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "vector_stats", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_DOUBLE, xlength(data_list)*sizeof(*vstats)/sizeof(double), vstats, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "prev", offset);

max_count=0;
for(LIBMVL_OFFSET64 i=0;i<first_idx_free;i++)
	if(count[i]>max_count)max_count=count[i];

mvl_add_list_entry(L, -1, "max_count", MVL_WVEC(libraries[idx].ctx, LIBMVL_VECTOR_INT64, max_count));
	
N2=1;
while(N2<first_idx_free)N2=N2<<1;
if(N2>first_idx_size) {
	error("Internal error: N2>first_idx_size (%lld > %lld)\n", N2, first_idx_size);
	} else {
	for(LIBMVL_OFFSET64 i=0;i<N2;i++)first[i]=-1;
	
	for(LIBMVL_OFFSET64 i=0;i<first_idx_free;i++) {
		LIBMVL_OFFSET64 j=mvl_randomize_bits64(first_hash[i]) & (N2-1);
		
		if(first[j]<0) {
			first_idx_prev[i]=-1;
			first[j]=i+1;
			} else {
			first_idx_prev[i]=first[j];
			first[j]=i+1;
			}
		}
	}
mvl_add_list_entry(L, -1, "first_mark", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, N2, first, LIBMVL_NO_METADATA));
mvl_add_list_entry(L, -1, "prev_mark", mvl_write_vector(libraries[idx].ctx, LIBMVL_VECTOR_INT64, first_idx_free, first_idx_prev, LIBMVL_NO_METADATA));

offset=mvl_write_named_list2(libraries[idx].ctx, L, "MVL_INDEX");
mvl_free_named_list(L);

free(vec_data);
free(vectors);
free(hash);
free(first);
free(prev);
free(count);
free(values);
free(first_idx);
free(first_idx_prev);
free(first_hash);

ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);

return(ans);	

cleanup1: {
	free(vec_data);
	free(vectors);
	free(vstats);
	free(hash);
	free(first);
	free(prev);
	free(values);
	free(first_idx);
	free(first_idx_prev);
	free(first_hash);
	error("Not enough memory");
	return(R_NilValue);
	}
}

void normalize_vector(SEXP sexp, LIBMVL_VEC_STATS *stats, LIBMVL_OFFSET64 i0, LIBMVL_OFFSET64 i1, double *out)
{
int data_idx;
LIBMVL_OFFSET64 data_offset;
LIBMVL_VECTOR *vec;
double *pd;
int *pi;
double scale, center;
scale=0.5*stats->scale;
center=1.5-stats->center*scale;
//fprintf(stderr, "scale=%g center=%g\n", scale, center);

if(i0>=i1)return;
switch(TYPEOF(sexp)) {
	case VECSXP: 
		decode_mvl_object(sexp, &data_idx, &data_offset);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			memset(out, 0, (i1-i0)*sizeof(*out));
			error("Provided vector is a list and not an MVL object");
			return;
			}
		mvl_normalize_vector(vec, stats, i0, i1, out);
		return;
	case REALSXP:
		pd=REAL(sexp);
		if(i1>xlength(sexp)) {
			memset(out, 0, (i1-i0)*sizeof(*out));
			error("Vector lengths do not match");
			i1=xlength(sexp);
			}
		for(LIBMVL_OFFSET64 i=i0;i<i1;i++)
			out[i-i0]=pd[i]*scale+center;
		return;
	case INTSXP:
		pi=INTEGER(sexp);
		if(i1>xlength(sexp)) {
			memset(out, 0, (i1-i0)*sizeof(*out));
			error("Vector lengths do not match");
			i1=xlength(sexp);
			}
		for(LIBMVL_OFFSET64 i=i0;i<i1;i++)
			out[i-i0]=pi[i]*scale+center;
		return;
	default:
		memset(out, 0, (i1-i0)*sizeof(*out));
		error("Cannot handle R vector of type %d", TYPEOF(sexp));
		return;
	}
}

/* Pass -1 to expected type to disable it */
int hash_vector_range(SEXP sexp, LIBMVL_OFFSET64 i0, LIBMVL_OFFSET64 i1, int expected_type, LIBMVL_OFFSET64 *out)
{
int data_idx;
LIBMVL_OFFSET64 data_offset;
LIBMVL_VECTOR *vec;
double *pd;
int *pi;
unsigned char *ps;
int err;
long long da;
double dd;
int warn_once=1;
SEXP sch;

if(i0>=i1)return 0;

switch(TYPEOF(sexp)) {
	case VECSXP: 
		decode_mvl_object(sexp, &data_idx, &data_offset);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			memset(out, 0, (i1-i0)*sizeof(*out));
			error("Provided vector is a list and not an MVL object");
			return -1;
			}
		if(0 && mvl_vector_type(vec)!=expected_type) {
			error("Vector types do not match: expected %d got %d", mvl_vector_type(vec), expected_type);
			}
		if((err=mvl_hash_range(i0, i1, out, 1, &vec, (void **)&(MVL_CONTEXT_DATA(libraries[data_idx].ctx)), &(MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx)), LIBMVL_ACCUMULATE_HASH))!=0) {
			memset(out, 0, (i1-i0)*sizeof(*out));
			error("Error computing hashes (%d)", err);
			return -1;
			}
		return 0;
	case REALSXP:
		pd=REAL(sexp);
		if(i1>xlength(sexp)) {
			memset(out, 0, (i1-i0)*sizeof(*out));
			error("Vector lengths do not match");
			i1=xlength(sexp);
			}
		switch(expected_type) {
			case LIBMVL_VECTOR_INT32:
			case LIBMVL_VECTOR_INT64:
				if(Rf_inherits(sexp, "integer64")) {
					long long int *pi64=(long long int *)pd;
					for(LIBMVL_OFFSET64 i=i0;i<i1;i++) {
						out[i-i0]=mvl_accumulate_int64_hash64(out[i-i0], &(pi64[i]), 1);
						}
					
					} else {
					for(LIBMVL_OFFSET64 i=i0;i<i1;i++) {
						dd=floor(pd[i]);
						if(dd!=pd[i] && warn_once) {
							warn_once=0;
							warning("numeric() values are not integer when quering integer vector, this warning is only issued once");
							}
						da=dd;
						out[i-i0]=mvl_accumulate_int64_hash64(out[i-i0], &(da), 1);
						}
					}
				break;
			case LIBMVL_VECTOR_FLOAT:
			case LIBMVL_VECTOR_DOUBLE:
				for(LIBMVL_OFFSET64 i=i0;i<i1;i++)
					out[i-i0]=mvl_accumulate_double_hash64(out[i-i0], &(pd[i]), 1);
				break;
			default:
				if(expected_type>=0) {
					error("using numeric() values to query MVL vector of type %d", expected_type);
					warn_once=0;
					}
				for(LIBMVL_OFFSET64 i=i0;i<i1;i++)
					out[i-i0]=mvl_accumulate_double_hash64(out[i-i0], &(pd[i]), 1);
				break;
			}
		return 0;
	case INTSXP:
		pi=INTEGER(sexp);
		if(i1>xlength(sexp)) {
			memset(out, 0, (i1-i0)*sizeof(*out));
			error("Vector lengths do not match");
			i1=xlength(sexp);
			}
		switch(expected_type) {
			case LIBMVL_VECTOR_INT32:
			case LIBMVL_VECTOR_INT64:
				for(LIBMVL_OFFSET64 i=i0;i<i1;i++)
					out[i-i0]=mvl_accumulate_int32_hash64(out[i-i0], &(pi[i]), 1);
				break;
			case LIBMVL_VECTOR_FLOAT:
			case LIBMVL_VECTOR_DOUBLE:
				for(LIBMVL_OFFSET64 i=i0;i<i1;i++) {
					dd=pi[i];
					out[i-i0]=mvl_accumulate_double_hash64(out[i-i0], &(dd), 1);
					}
				break;
			default:
				if(expected_type>=0) {
					error("using integer() values to query MVL vector of type %d", expected_type);
					warn_once=0;
					}
				for(LIBMVL_OFFSET64 i=i0;i<i1;i++)
					out[i-i0]=mvl_accumulate_int32_hash64(out[i-i0], &(pi[i]), 1);
				break;
			}
		return 0;
	case STRSXP:
		if(i1>xlength(sexp)) {
			memset(out, 0, (i1-i0)*sizeof(*out));
			error("Vector lengths do not match");
			i1=xlength(sexp);
			}
		/* TODO: NA_STRING in R is just "NA" we might, or might not want to alter the code below */
		for(LIBMVL_OFFSET64 i=i0;i<i1;i++) {
			sch=STRING_ELT(sexp, i);
			if(sch==NA_STRING) 
				out[i-i0]=mvl_accumulate_hash64(out[i-i0], (unsigned char*)MVL_NA_STRING, MVL_NA_STRING_LENGTH);
				else {
				ps=(unsigned char *)CHAR(sch);
				out[i-i0]=mvl_accumulate_hash64(out[i-i0], ps, xlength(sch));
				}
			}
		
		return 0;
	default:
		memset(out, 0, (i1-i0)*sizeof(*out));
		error("Cannot handle R vector of type %d", TYPEOF(sexp));
		return 0;
	}
}

SEXP get_neighbors(SEXP spatial_index, SEXP data_list) 
{
LIBMVL_OFFSET64 data_offset, index_offset, *query_mark, Nv, N2, indices_size, indices_free, *indices, ball_size, Nbits;
int data_idx, index_idx;
LIBMVL_VECTOR *vec_bits, *vec_first, *vec_first_mark, *vec_prev_mark, *vec_mark, *vec_prev, *vec, *vec_stats, *vec_max_count;
SEXP ans, sa;
double *values, *pd;
LIBMVL_NAMED_LIST *L;
int *bits;
long long *first, *first_mark, *prev_mark, *mark, *prev, max_count;
LIBMVL_VEC_STATS *vstats;
char *ball;

if(TYPEOF(data_list)!=VECSXP) {
	error("Second argument should be a list (or data frame) of vectors to query");
	return(R_NilValue);
	}

decode_mvl_object(spatial_index, &index_idx, &index_offset);
L=get_mvl_named_list(index_idx, index_offset);

if(L==NULL) {
	error("Not a spatial index (1)");
	return(R_NilValue);
	}

vec_bits=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "bits"));
vec_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "mark"));
vec_first=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "first"));
vec_first_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "first_mark"));
vec_prev_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "prev_mark"));
vec_prev=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "prev"));
vec_stats=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "vector_stats"));
vec_max_count=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "max_count"));

if(vec_bits==NULL || vec_mark==NULL || vec_first==NULL || vec_first_mark==NULL || vec_prev_mark==NULL || vec_prev==NULL || vec_stats==NULL || vec_max_count==NULL) {
	mvl_free_named_list(L);
	error("Not a spatial index (2)");
	return(R_NilValue);
	}

if(mvl_vector_type(vec_bits)!=LIBMVL_VECTOR_INT32 
	|| mvl_vector_type(vec_first)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_first_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_prev_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_prev)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_stats)!=LIBMVL_VECTOR_DOUBLE
	|| mvl_vector_type(vec_max_count)!=LIBMVL_VECTOR_INT64
	) {
	mvl_free_named_list(L);
	error("Not a spatial index (3)");
	return(R_NilValue);
	}
	
N2=mvl_vector_length(vec_first_mark);
	
bits=mvl_vector_data_int32(vec_bits);
Nbits=mvl_vector_length(vec_bits);

if(Nbits!=length(data_list) || length(data_list)==0) {
	mvl_free_named_list(L);
	error("Query columns do not match spatial index: %d vs %llu", length(data_list), Nbits);
	return(R_NilValue);
	}
	
if(Nbits*sizeof(LIBMVL_VEC_STATS)!=mvl_vector_length(vec_stats)*sizeof(double)) {
	mvl_free_named_list(L);
	error("Not a spatial index (4) : malformed vector statistics");
	return(R_NilValue);
	}
	
/* This cutoff is determined by the call to calloc() to allocate ball below */
if(Nbits>36) {
	mvl_free_named_list(L);
	error("Nbits=%llu is too large (>36)", Nbits);
	return(R_NilValue);
	}
	
	
vstats=(LIBMVL_VEC_STATS *)mvl_vector_data_double(vec_stats);

first_mark=mvl_vector_data_int64(vec_first_mark);
prev_mark=mvl_vector_data_int64(vec_prev_mark);
mark=mvl_vector_data_int64(vec_mark);
prev=mvl_vector_data_int64(vec_prev);
first=mvl_vector_data_int64(vec_first);
max_count=mvl_vector_data_int64(vec_max_count)[0];


switch(TYPEOF(VECTOR_ELT(data_list, 0))) {
	case REALSXP:
	case INTSXP:
		Nv=xlength(VECTOR_ELT(data_list, 0));
		break;
	case VECSXP:
		decode_mvl_object(PROTECT(VECTOR_ELT(data_list, 0)), &data_idx, &data_offset);
		UNPROTECT(1);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			mvl_free_named_list(L);
			error("Not an MVL object");
			return(R_NilValue);
			}
		Nv=mvl_vector_length(vec);
		if(mvl_vector_type(vec)==LIBMVL_PACKED_LIST64)Nv--;
		break;
	default:
		mvl_free_named_list(L);
		error("Cannot handle R vector of type %d", TYPEOF(VECTOR_ELT(data_list, 0)));
		return(R_NilValue);
		break;
	}
	
ball_size=1;
LIBMVL_OFFSET64 ball_size_check=(1LLU<<62)/Nbits;
for(int i=0;i<Nbits;i++) {
	if(ball_size>ball_size_check) {
		mvl_free_named_list(L);
		error("Too many bits: %llu", Nbits);
		return(R_NilValue);		
		}
	ball_size*=3;
	}
	
values=calloc(Nv, sizeof(*values));
query_mark=calloc(Nv, sizeof(*query_mark));
indices_size=max_count*ball_size;
indices=calloc(indices_size, sizeof(*indices));
ball=calloc(ball_size*Nbits, sizeof(*ball));

if(values==NULL || query_mark==NULL || indices==NULL || ball==NULL) {
	free(values);
	free(query_mark);
	free(indices);
	free(ball);
	mvl_free_named_list(L);
	error("Not enough memory Nv=%llu indices_size=%llu ball_size=%llu", Nv, indices_size, ball_size);
	return(R_NilValue);
	}
	
for(long long b=0;b<ball_size; b++) {
	long long b0=b;
	for(int i=0;i<Nbits;i++) {
		ball[b*Nbits+i]=b0 % 3;
		b0=b0/3;
		}
	}
	
memset(query_mark, 0, Nv*sizeof(*query_mark));

for(int i=0;i<Nbits;i++) {
	int shift=bits[i];
	int mult=1<<shift;
	int mask=mult-1;
	if(shift>30) {
		free(values);
		free(query_mark);
		free(indices);
		free(ball);
		mvl_free_named_list(L);
		error("Too many bits [%d]=%d", i, shift);
		return(R_NilValue);		
		}
	normalize_vector(PROTECT(VECTOR_ELT(data_list, i)), &(vstats[i]), 0, Nv, values);
	UNPROTECT(1);
	for(LIBMVL_OFFSET64 k=0;k<Nv;k++) {
		int m=floor(values[k]*mult)-mult;
		if(m<0)m=0;
		if(m>mask)m=mask;
		query_mark[k]=query_mark[k]<<shift | (m);
		//fprintf(stderr, "%d %lld m=%d shift=%d mult=%d mask=%d mark=%lld value=%g\n", i, k, m, shift, mult, mask, query_mark[k], values[k]);
		}
	}

ans=PROTECT(allocVector(VECSXP, Nv));	
	
for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	indices_free=0;
	
	for(long long b=0;b<ball_size;b++) {
		LIBMVL_OFFSET64 center_mark=query_mark[i];
		LIBMVL_OFFSET64 nmark=0;
		int shift=0;
		int skip=0;
		
		for(int j=Nbits-1;j>=0;j--) {
			LIBMVL_OFFSET64 mask=(1LLU<<bits[j])-1;
			LIBMVL_OFFSET64 pm=(center_mark>>shift) & mask;
			char nudge=ball[b*Nbits+j];
			if(nudge==2) {
				if(pm==mask) {
					skip=1;
					break;
					}
				pm++;
				} else
			if(nudge==0) {
				if(pm==0) {
					skip=1;
					break;
					}
				pm--;
				}
			nmark|=pm<<shift;
			shift+=bits[j];
			}
		if(skip)continue;
			
		//fprintf(stderr, "b=%lld center=0x%08llx mark=%08llx (%lld %lld)\n", b, center_mark, nmark, center_mark, nmark);
		
		LIBMVL_OFFSET64 j=mvl_randomize_bits64(nmark) & (N2-1);
		long long k;

		
		//fprintf(stderr, "%lld %lld\n", query_mark[i], j);
		
		k=first_mark[j];
		while(k>=0) {
			if(mark[k-1]==nmark)break;
			k=prev_mark[k-1];
			}
		if(k<0)continue;
		
	//	fprintf(stderr, "%lld %lld %lld\n", query_mark[i], j, k);
		
		for(long long m=first[k-1]; m>=0 ; m=prev[m-1]) {
			indices[indices_free]=m;
			indices_free++;
			}
			
		if(indices_free>indices_size) {
			Rprintf("*** INTERNAL ERROR: array overflow");
			}
		}
	
	sa=PROTECT(allocVector(REALSXP, indices_free));
	pd=REAL(sa);
	for(LIBMVL_OFFSET64 m=0;m<indices_free;m++)
		pd[m]=indices[m];
	SET_VECTOR_ELT(ans, i, sa);
	UNPROTECT(1);
	}
	
free(values);
free(query_mark);
free(indices);
free(ball);
mvl_free_named_list(L);

UNPROTECT(1);
return(ans);
}

SEXP neighbors_lapply(SEXP spatial_index, SEXP data_list, SEXP fn, SEXP env) 
{
LIBMVL_OFFSET64 data_offset, index_offset, *query_mark, Nv, N2, indices_size, indices_free, *indices, Nbits, ball_size;
int data_idx, index_idx;
LIBMVL_VECTOR *vec_bits, *vec_first, *vec_first_mark, *vec_prev_mark, *vec_mark, *vec_prev, *vec, *vec_stats, *vec_max_count;
SEXP ans, sa, sa2, R_fcall, tmp;
double *values, *pd, *pd2;
LIBMVL_NAMED_LIST *L;
int *bits;
long long *first, *first_mark, *prev_mark, *mark, *prev, max_count;
LIBMVL_VEC_STATS *vstats;
char *ball;

if(TYPEOF(data_list)!=VECSXP) {
	error("Second argument should be a list (or data frame) of vectors to query");
	return(R_NilValue);
	}

decode_mvl_object(spatial_index, &index_idx, &index_offset);
L=get_mvl_named_list(index_idx, index_offset);

if(L==NULL) {
	error("Not a spatial index (1)");
	return(R_NilValue);
	}

vec_bits=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "bits"));
vec_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "mark"));
vec_first=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "first"));
vec_first_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "first_mark"));
vec_prev_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "prev_mark"));
vec_prev=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "prev"));
vec_stats=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "vector_stats"));
vec_max_count=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "max_count"));

if(vec_bits==NULL || vec_mark==NULL || vec_first==NULL || vec_first_mark==NULL || vec_prev_mark==NULL || vec_prev==NULL || vec_stats==NULL || vec_max_count==NULL) {
	mvl_free_named_list(L);
	error("Not a spatial index (2)");
	return(R_NilValue);
	}

if(mvl_vector_type(vec_bits)!=LIBMVL_VECTOR_INT32 
	|| mvl_vector_type(vec_first)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_first_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_prev_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_prev)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_stats)!=LIBMVL_VECTOR_DOUBLE
	|| mvl_vector_type(vec_max_count)!=LIBMVL_VECTOR_INT64
	) {
	mvl_free_named_list(L);
	error("Not a spatial index (3)");
	return(R_NilValue);
	}
	
N2=mvl_vector_length(vec_first_mark);
	
bits=mvl_vector_data_int32(vec_bits);
Nbits=mvl_vector_length(vec_bits);

if(Nbits!=length(data_list) || length(data_list)==0) {
	mvl_free_named_list(L);
	error("Query columns do not match spatial index: %d vs %llu", length(data_list), Nbits);
	return(R_NilValue);
	}
	
if(Nbits*sizeof(LIBMVL_VEC_STATS)!=mvl_vector_length(vec_stats)*sizeof(double)) {
	mvl_free_named_list(L);
	error("Not a spatial index (4) : malformed vectors statistics");
	return(R_NilValue);
	}
	
vstats=(LIBMVL_VEC_STATS *)mvl_vector_data_double(vec_stats);

first_mark=mvl_vector_data_int64(vec_first_mark);
prev_mark=mvl_vector_data_int64(vec_prev_mark);
mark=mvl_vector_data_int64(vec_mark);
prev=mvl_vector_data_int64(vec_prev);
first=mvl_vector_data_int64(vec_first);
max_count=mvl_vector_data_int64(vec_max_count)[0];


switch(TYPEOF(VECTOR_ELT(data_list, 0))) {
	case REALSXP:
	case INTSXP:
		Nv=xlength(VECTOR_ELT(data_list, 0));
		break;
	case VECSXP:
		decode_mvl_object(PROTECT(VECTOR_ELT(data_list, 0)), &data_idx, &data_offset);
		UNPROTECT(1);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			mvl_free_named_list(L);
			error("Not an MVL object");
			return(R_NilValue);
			}
		Nv=mvl_vector_length(vec);
		if(mvl_vector_type(vec)==LIBMVL_PACKED_LIST64)Nv--;
		break;
	default:
		mvl_free_named_list(L);
		error("Cannot handle R vector of type %d", TYPEOF(VECTOR_ELT(data_list, 0)));
		return(R_NilValue);
		break;
	}
	
ball_size=1;
LIBMVL_OFFSET64 ball_size_check=(1LLU<<62)/Nbits;
for(int i=0;i<Nbits;i++) {
	if(ball_size>ball_size_check) {
		mvl_free_named_list(L);
		error("Too many bits: %llu", Nbits);
		return(R_NilValue);		
		}
	ball_size*=3;
	}

values=calloc(Nv, sizeof(*values));
query_mark=calloc(Nv, sizeof(*query_mark));
indices_size=max_count*ball_size;
indices=calloc(indices_size, sizeof(*indices));
ball=calloc(ball_size*Nbits, sizeof(*ball));

if(values==NULL || query_mark==NULL || indices==NULL || ball==NULL) {
	free(values);
	free(query_mark);
	free(indices);
	free(ball);
	mvl_free_named_list(L);
	error("Not enough memory Nv=%llu indices_size=%llu ball_size=%llu", Nv, indices_size, ball_size);
	return(R_NilValue);
	}

for(long long b=0;b<ball_size; b++) {
	long long b0=b;
	for(int i=0;i<Nbits;i++) {
		ball[b*Nbits+i]=b0 % 3;
		b0=b0/3;
		}
	}
	
memset(query_mark, 0, Nv*sizeof(*query_mark));

for(int i=0;i<Nbits;i++) {
	int shift=bits[i];
	int mult=1<<shift;
	int mask=mult-1;
	if(shift>30) {
		free(values);
		free(query_mark);
		free(indices);
		free(ball);
		mvl_free_named_list(L);
		error("Too many bits [%d]=%d", i, shift);
		return(R_NilValue);		
		}
	normalize_vector(PROTECT(VECTOR_ELT(data_list, i)), &(vstats[i]), 0, Nv, values);
	UNPROTECT(1);
	for(LIBMVL_OFFSET64 k=0;k<Nv;k++) {
		int m=floor(values[k]*mult)-mult;
		if(m<0)m=0;
		if(m>mask)m=mask;
		query_mark[k]=query_mark[k]<<shift | (m);
		//fprintf(stderr, "%d %lld m=%d shift=%d mult=%d mask=%d mark=%lld value=%g\n", i, k, m, shift, mult, mask, query_mark[k], values[k]);
		}
	}

ans=PROTECT(allocVector(VECSXP, Nv));	

R_fcall = PROTECT(lang3(fn, R_NilValue, R_NilValue));
	
sa=PROTECT(allocVector(REALSXP, indices_size));
// ENABLE_REFCNT(sa);
// INCREMENT_REFCNT(sa);
// INCREMENT_NAMED(sa);
pd=REAL(sa);



for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	indices_free=0;
	
	for(long long b=0;b<ball_size;b++) {
		LIBMVL_OFFSET64 center_mark=query_mark[i];
		LIBMVL_OFFSET64 nmark=0;
		int shift=0;
		int skip=0;
		
		for(int j=Nbits-1;j>=0;j--) {
			LIBMVL_OFFSET64 mask=(1LLU<<bits[j])-1;
			LIBMVL_OFFSET64 pm=(center_mark>>shift) & mask;
			char nudge=ball[b*Nbits+j];
			if(nudge==2) {
				if(pm==mask) {
					skip=1;
					break;
					}
				pm++;
				} else
			if(nudge==0) {
				if(pm==0) {
					skip=1;
					break;
					}
				pm--;
				}
			nmark|=pm<<shift;
			shift+=bits[j];
			}
		if(skip)continue;
			
		//fprintf(stderr, "b=%lld center=0x%08llx mark=%08llx (%lld %lld)\n", b, center_mark, nmark, center_mark, nmark);
		
		LIBMVL_OFFSET64 j=mvl_randomize_bits64(nmark) & (N2-1);
		long long k;

		
		//fprintf(stderr, "%lld %lld\n", query_mark[i], j);
		
		k=first_mark[j];
		while(k>=0) {
			if(mark[k-1]==nmark)break;
			k=prev_mark[k-1];
			}
		if(k<0)continue;
		
	//	fprintf(stderr, "%lld %lld %lld\n", query_mark[i], j, k);
		
		for(long long m=first[k-1]; m>=0 ; m=prev[m-1]) {
			pd[indices_free]=m;
			indices_free++;
			}
			
		if(indices_free>indices_size) {
			Rprintf("*** INTERNAL ERROR: array overflow");
			}
		}

	//SETLENGTH(sa, indices_free);
	
	sa2=PROTECT(allocVector(REALSXP, indices_free));
	// ENABLE_REFCNT(sa);
	// INCREMENT_REFCNT(sa);
	// INCREMENT_NAMED(sa);
	pd2=REAL(sa2);
	
	for(LIBMVL_OFFSET64 m=0;m<indices_free;m++) pd2[m]=pd[m];
	
	SETCADR(R_fcall, ScalarReal(i+1));
	SETCADDR(R_fcall, sa2);
//	fprintf(stderr, "%lld %d %d %d (a)\n", i, MAYBE_REFERENCED(sa), -1, -1);
	tmp=PROTECT(eval(R_fcall, env));
//	if(MAYBE_REFERENCED(tmp))tmp=duplicate(tmp);
//	fprintf(stderr, "%lld %d %d %d (b)\n", i, MAYBE_REFERENCED(sa), -1, MAYBE_REFERENCED(tmp));

	SET_VECTOR_ELT(ans, i, tmp);
	UNPROTECT(2);
	}
	
free(values);
free(query_mark);
free(indices);
free(ball);
mvl_free_named_list(L);

UNPROTECT(3);
return(ans);
}

SEXP neighbors_matches(SEXP spatial_index, SEXP data_list) 
{
LIBMVL_OFFSET64 data_offset, index_offset, *query_mark, Nv, N2, Nbits, ball_size;
int data_idx, index_idx;
LIBMVL_VECTOR *vec_bits, *vec_first, *vec_first_mark, *vec_prev_mark, *vec_mark, *vec_prev, *vec, *vec_stats, *vec_max_count;
double *values;
LIBMVL_NAMED_LIST *L;
int *bits;
long long *first, *first_mark, *prev_mark, *mark, *prev;
LIBMVL_VEC_STATS *vstats;
char *ball;

if(TYPEOF(data_list)!=VECSXP) {
	error("Second argument should be a list (or data frame) of vectors to query");
	return(R_NilValue);
	}

decode_mvl_object(spatial_index, &index_idx, &index_offset);
L=get_mvl_named_list(index_idx, index_offset);

if(L==NULL) {
	error("Not a spatial index (1)");
	return(R_NilValue);
	}

vec_bits=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "bits"));
vec_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "mark"));
vec_first=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "first"));
vec_first_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "first_mark"));
vec_prev_mark=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "prev_mark"));
vec_prev=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "prev"));
vec_stats=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "vector_stats"));
vec_max_count=get_mvl_vector(index_idx, mvl_find_list_entry(L, -1, "max_count"));

if(vec_bits==NULL || vec_mark==NULL || vec_first==NULL || vec_first_mark==NULL || vec_prev_mark==NULL || vec_prev==NULL || vec_stats==NULL || vec_max_count==NULL) {
	mvl_free_named_list(L);
	error("Not a spatial index (2)");
	return(R_NilValue);
	}

if(mvl_vector_type(vec_bits)!=LIBMVL_VECTOR_INT32 
	|| mvl_vector_type(vec_first)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_first_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_prev_mark)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_prev)!=LIBMVL_VECTOR_INT64
	|| mvl_vector_type(vec_stats)!=LIBMVL_VECTOR_DOUBLE
	|| mvl_vector_type(vec_max_count)!=LIBMVL_VECTOR_INT64
	) {
	mvl_free_named_list(L);
	error("Not a spatial index (3)");
	return(R_NilValue);
	}
	
N2=mvl_vector_length(vec_first_mark);
	
bits=mvl_vector_data_int32(vec_bits);
Nbits=mvl_vector_length(vec_bits);

if(Nbits!=length(data_list) || length(data_list)==0) {
	mvl_free_named_list(L);
	error("Query columns do not match spatial index: %d vs %llu", length(data_list), Nbits);
	return(R_NilValue);
	}
	
if(Nbits*sizeof(LIBMVL_VEC_STATS)!=mvl_vector_length(vec_stats)*sizeof(double)) {
	mvl_free_named_list(L);
	error("Not a spatial index (4) : malformed vectors statistics");
	return(R_NilValue);
	}
	
vstats=(LIBMVL_VEC_STATS *)mvl_vector_data_double(vec_stats);

first_mark=mvl_vector_data_int64(vec_first_mark);
prev_mark=mvl_vector_data_int64(vec_prev_mark);
mark=mvl_vector_data_int64(vec_mark);
prev=mvl_vector_data_int64(vec_prev);
first=mvl_vector_data_int64(vec_first);


switch(TYPEOF(VECTOR_ELT(data_list, 0))) {
	case REALSXP:
	case INTSXP:
		Nv=xlength(VECTOR_ELT(data_list, 0));
		break;
	case VECSXP:
		decode_mvl_object(PROTECT(VECTOR_ELT(data_list, 0)), &data_idx, &data_offset);
		UNPROTECT(1);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			mvl_free_named_list(L);
			error("Not an MVL object");
			return(R_NilValue);
			}
		Nv=mvl_vector_length(vec);
		if(mvl_vector_type(vec)==LIBMVL_PACKED_LIST64)Nv--;
		break;
	default:
		mvl_free_named_list(L);
		error("Cannot handle R vector of type %d", TYPEOF(VECTOR_ELT(data_list, 0)));
		return(R_NilValue);
		break;
	}
	
ball_size=1;
LIBMVL_OFFSET64 ball_size_check=(1LLU<<62)/Nbits;
for(int i=0;i<Nbits;i++) {
	if(ball_size>ball_size_check) {
		mvl_free_named_list(L);
		error("Too many bits: %llu", Nbits);
		return(R_NilValue);		
		}
	ball_size*=3;
	}

values=calloc(Nv, sizeof(*values));
query_mark=calloc(Nv, sizeof(*query_mark));
ball=calloc(ball_size*Nbits, sizeof(*ball));

if(values==NULL || query_mark==NULL || ball==NULL) {
	free(values);
	free(query_mark);
	free(ball);
	mvl_free_named_list(L);
	error("Not enough memory Nv=%llu ball_size=%llu", Nv, ball_size);
	return(R_NilValue);
	}

for(long long b=0;b<ball_size; b++) {
	long long b0=b;
	for(int i=0;i<Nbits;i++) {
		ball[b*Nbits+i]=b0 % 3;
		b0=b0/3;
		}
	}


memset(query_mark, 0, Nv*sizeof(*query_mark));

for(int i=0;i<Nbits;i++) {
	int shift=bits[i];
	int mult=1<<shift;
	int mask=mult-1;
	if(shift>30) {
		free(values);
		free(query_mark);
		free(ball);
		mvl_free_named_list(L);
		error("Too many bits [%d]=%d", i, shift);
		return(R_NilValue);		
		}
	normalize_vector(PROTECT(VECTOR_ELT(data_list, i)), &(vstats[i]), 0, Nv, values);
	UNPROTECT(1);
	for(LIBMVL_OFFSET64 k=0;k<Nv;k++) {
		int m=floor(values[k]*mult)-mult;
		if(m<0)m=0;
		if(m>mask)m=mask;
		query_mark[k]=query_mark[k]<<shift | (m);
		//fprintf(stderr, "%d %lld m=%d shift=%d mult=%d mask=%d mark=%lld value=%g\n", i, k, m, shift, mult, mask, query_mark[k], values[k]);
		}
	}

/* TODO allocate accumulation arrays */
SEXP stretches=PROTECT(allocVector(REALSXP, Nv+1));
double *stretches_data=REAL(stretches);

double *tmp_index0, *tmp_index1;
LIBMVL_OFFSET64 tmp_index_free=0, tmp_index_size;

tmp_index_size=1024;

tmp_index0=calloc(tmp_index_size, sizeof(*tmp_index0));
tmp_index1=calloc(tmp_index_size, sizeof(*tmp_index1));
if(tmp_index0==NULL || tmp_index1==NULL) {
	free(tmp_index0);
	free(tmp_index1);
	free(values);
	free(query_mark);
	free(ball);
	mvl_free_named_list(L);
	error("Out of memory");
	}

stretches_data[0]=1;
for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {

	LIBMVL_OFFSET64 matches=0;
	
	for(long long b=0;b<ball_size;b++) {
		LIBMVL_OFFSET64 center_mark=query_mark[i];
		LIBMVL_OFFSET64 nmark=0;
		int shift=0;
		int skip=0;
		
		for(int j=Nbits-1;j>=0;j--) {
			LIBMVL_OFFSET64 mask=(1LLU<<bits[j])-1;
			LIBMVL_OFFSET64 pm=(center_mark>>shift) & mask;
			char nudge=ball[b*Nbits+j];
			if(nudge==2) {
				if(pm==mask) {
					skip=1;
					break;
					}
				pm++;
				} else
			if(nudge==0) {
				if(pm==0) {
					skip=1;
					break;
					}
				pm--;
				}
			nmark|=pm<<shift;
			shift+=bits[j];
			}
		if(skip)continue;
			
		//fprintf(stderr, "b=%lld center=0x%08llx mark=%08llx (%lld %lld)\n", b, center_mark, nmark, center_mark, nmark);
		
		LIBMVL_OFFSET64 j=mvl_randomize_bits64(nmark) & (N2-1);
		long long k;

		
		//fprintf(stderr, "%lld %lld\n", query_mark[i], j);
		
		k=first_mark[j];
		while(k>=0) {
			if(mark[k-1]==nmark)break;
			k=prev_mark[k-1];
			}
		if(k<0)continue;
		
	//	fprintf(stderr, "%lld %lld %lld\n", query_mark[i], j, k);
		
		for(long long m=first[k-1]; m>=0 ; m=prev[m-1]) {
			if(tmp_index_free>=tmp_index_size) {
				tmp_index_size*=2;
				double *p;
				
				p=calloc(tmp_index_size, sizeof(*p));
				if(p==NULL) {
					free(tmp_index0);
					free(tmp_index1);
					free(values);
					free(query_mark);
					free(ball);
					mvl_free_named_list(L);
					error("Out of memory");
					}
				if(tmp_index_free>0)memcpy(p, tmp_index0, tmp_index_free*sizeof(*p));
				free(tmp_index0);
				tmp_index0=p;
				
				p=calloc(tmp_index_size, sizeof(*p));
				if(p==NULL) {
					free(tmp_index0);
					free(tmp_index1);
					free(values);
					free(query_mark);
					free(ball);
					mvl_free_named_list(L);
					error("Out of memory");
					}
				if(tmp_index_free>0)memcpy(p, tmp_index1, tmp_index_free*sizeof(*p));
				free(tmp_index1);
				tmp_index1=p;
				}
			tmp_index0[tmp_index_free]=i+1;
			tmp_index1[tmp_index_free]=m;
			tmp_index_free++;
			matches++;
			}
		}
	if(matches<1) {
		if(tmp_index_free>=tmp_index_size) {
			tmp_index_size*=2;
			double *p;
			
			p=calloc(tmp_index_size, sizeof(*p));
			if(p==NULL) {
				free(tmp_index0);
				free(tmp_index1);
				free(values);
				free(query_mark);
				free(ball);
				mvl_free_named_list(L);
				error("Out of memory");
				}
			if(tmp_index_free>0)memcpy(p, tmp_index0, tmp_index_free*sizeof(*p));
			free(tmp_index0);
			tmp_index0=p;
			
			p=calloc(tmp_index_size, sizeof(*p));
			if(p==NULL) {
				free(tmp_index0);
				free(tmp_index1);
				free(values);
				free(query_mark);
				free(ball);
				mvl_free_named_list(L);
				error("Out of memory");
				}
			if(tmp_index_free>0)memcpy(p, tmp_index1, tmp_index_free*sizeof(*p));
			free(tmp_index1);
			tmp_index1=p;
			}
		tmp_index0[tmp_index_free]=i+1;
		tmp_index1[tmp_index_free]=NA_REAL;
		tmp_index_free++;		
		}
	stretches_data[i+1]=tmp_index_free+1;		
	}
	
free(values);
free(query_mark);
free(ball);
mvl_free_named_list(L);

SEXP ans=PROTECT(allocVector(VECSXP, 3));
SEXP index0=PROTECT(allocVector(REALSXP, tmp_index_free));
SEXP index1=PROTECT(allocVector(REALSXP, tmp_index_free));
SEXP names=PROTECT(allocVector(STRSXP, 3));

memcpy(REAL(index0), tmp_index0, tmp_index_free*sizeof(double));
memcpy(REAL(index1), tmp_index1, tmp_index_free*sizeof(double));

free(tmp_index0);
free(tmp_index1);

SET_VECTOR_ELT(ans, 0, index0);
SET_VECTOR_ELT(ans, 1, index1);
SET_VECTOR_ELT(ans, 2, stretches);

SET_STRING_ELT(names, 0, Rf_mkChar("index0"));
SET_STRING_ELT(names, 1, Rf_mkChar("index1"));
SET_STRING_ELT(names, 2, Rf_mkChar("stretches"));
Rf_setAttrib(ans, R_NamesSymbol, names);

UNPROTECT(5);
return(ans);
}

SEXP get_groups(SEXP prev, SEXP indices) 
{
LIBMVL_OFFSET64 count, data_offset, k, N, *v_idx, Nv;
int data_idx;
LIBMVL_VECTOR *vec;
SEXP ans;
double *apd;

decode_mvl_object(prev, &data_idx, &data_offset);
vec=get_mvl_vector(data_idx, data_offset);

if(vec==NULL) {
	error("Not an MVL object");
	return(R_NilValue);
	}
	
Nv=mvl_vector_length(vec);
	
if(get_indices(indices, vec, &N, &v_idx)) {
	return(R_NilValue);		
	}
	
count=0;
switch(mvl_vector_type(vec)) {
	case LIBMVL_VECTOR_INT64: {
		long long *pi=mvl_vector_data_int64(vec);
		for(LIBMVL_OFFSET64 i=0;i<N;i++) {
			k=v_idx[i];
			while(k>=0 && k<Nv) {
				k=pi[k]-1;
				count++;
				}
			}
		break;
		}
	case LIBMVL_VECTOR_INT32: {
		int *pi=mvl_vector_data_int32(vec);
		for(LIBMVL_OFFSET64 i=0;i<N;i++) {
			k=v_idx[i];
			while(k>=0 && k<Nv) {
				k=pi[k]-1;
				count++;
				}
			}
		break;
		}
	case LIBMVL_VECTOR_DOUBLE: {
		double *pi=mvl_vector_data_double(vec);
		for(LIBMVL_OFFSET64 i=0;i<N;i++) {
			k=v_idx[i];
			while(k>=0 && k<Nv) {
				k=pi[k]-1;
				count++;
				}
			}
		break;
		}
	default:
		free(v_idx);
		error("Cannot process MVL vector of type %d\n", mvl_vector_type(vec));
		return(R_NilValue);
	}
	
ans=PROTECT(allocVector(REALSXP, count));
apd=REAL(ans);

count=0;
switch(mvl_vector_type(vec)) {
	case LIBMVL_VECTOR_INT64: {
		long long *pi=mvl_vector_data_int64(vec);
		for(LIBMVL_OFFSET64 i=0;i<N;i++) {
			k=v_idx[i];
			while(k>=0 && k<Nv) {
				apd[count]=k+1;
				k=pi[k]-1;
				count++;
				}
			}
		break;
		}
	case LIBMVL_VECTOR_INT32: {
		int *pi=mvl_vector_data_int32(vec);
		for(LIBMVL_OFFSET64 i=0;i<N;i++) {
			k=v_idx[i];
			while(k>=0 && k<Nv) {
				apd[count]=k+1;
				k=pi[k]-1;
				count++;
				}
			}
		break;
		}
	case LIBMVL_VECTOR_DOUBLE: {
		double *pi=mvl_vector_data_double(vec);
		for(LIBMVL_OFFSET64 i=0;i<N;i++) {
			k=v_idx[i];
			while(k>=0 && k<Nv) {
				apd[count]=k+1;
				k=pi[k]-1;
				count++;
				}
			}
		break;
		}
	default:
		free(v_idx);
		error("Cannot process MVL vector of type %d\n", mvl_vector_type(vec));
		return(R_NilValue);
	}

free(v_idx);
UNPROTECT(1);
return(ans);
}

SEXP find_matches(SEXP data_list0, SEXP indices0, SEXP data_list1, SEXP indices1)
{
int data_idx;

LIBMVL_OFFSET64 data_offset, i, pairs_size;

double *pd;
int err;

void **vec_data0, **vec_data1;
LIBMVL_VECTOR **vectors0, **vectors1;
LIBMVL_OFFSET64 *v_idx0, *v_idx1, *key_hash, *key_last, *key_match_indices, *match_indices, *vec_data0_length, *vec_data1_length;
LIBMVL_OFFSET64 N0, N1;

HASH_MAP *hm;

SEXP ans, obj;
	
if(TYPEOF(data_list0)!=VECSXP) {
	error("find_matches first argument must be a list of data to merge");
	return(R_NilValue);
	}

if(TYPEOF(data_list1)!=VECSXP) {
	error("find_matches third argument must be a list of data to merge");
	return(R_NilValue);
	}

if(xlength(data_list0)<1 || xlength(data_list1)<1) {
	error("Vector lists should not be empty");
	return(R_NilValue);
	}

if(xlength(data_list0)!=xlength(data_list1)) {
	error("Vector lists should have the same number of vectors");
	return(R_NilValue);
	}
	
if(TYPEOF(indices0)!=NILSXP && xlength(indices0)<1) {
	error("Nothing to merge");
	return(R_NilValue);
	}

if(TYPEOF(indices1)!=NILSXP && xlength(indices1)<1) {
	error("Nothing to merge");
	return(R_NilValue);
	}
	
//Rprintf("Allocating vectors\n");
	
vec_data0=calloc(xlength(data_list0), sizeof(*vec_data0));
vec_data0_length=calloc(xlength(data_list0), sizeof(*vec_data0_length));
vectors0=calloc(xlength(data_list0), sizeof(*vectors0));
vec_data1=calloc(xlength(data_list1), sizeof(*vec_data1));
vec_data1_length=calloc(xlength(data_list1), sizeof(*vec_data1_length));
vectors1=calloc(xlength(data_list1), sizeof(*vectors1));
if(vec_data0==NULL || vec_data0_length==NULL || vectors0==NULL || vec_data1==NULL || vec_data1_length==NULL || vectors1==NULL) {
	free(vec_data0);
	free(vectors0);
	free(vec_data1);
	free(vectors1);
	free(vec_data0_length);
	free(vec_data1_length);
	error("Not enough memory");
	return(R_NilValue);
	}
	
//Rprintf("Computing data lists\n");
for(LIBMVL_OFFSET64 k=0;k<xlength(data_list0);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list0, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors0[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors0[k]==NULL) {
		free(vec_data0);
		free(vectors0);
		free(vec_data1);
		free(vectors1);
		free(vec_data0_length);
		free(vec_data1_length);
		error("Invalid MVL object in first data list");
		return(R_NilValue);
		}
		
	vec_data0[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data0_length[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list1, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors1[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors1[k]==NULL) {
		free(vec_data0);
		free(vectors0);
		free(vec_data1);
		free(vectors1);
		free(vec_data0_length);
		free(vec_data1_length);
		error("Invalid MVL object in second data list");
		return(R_NilValue);
		}
		
	vec_data1[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data1_length[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	
	if(mvl_vector_type(vectors0[k])!=mvl_vector_type(vectors1[k])) {
		free(vec_data0);
		free(vectors0);
		free(vec_data1);
		free(vectors1);
		free(vec_data0_length);
		free(vec_data1_length);
		error("Vector types do not match");
		return(R_NilValue);
		}
	}
	
//Rprintf("Extracting index0\n");
if(get_indices(indices0, vectors0[0], &N0, &v_idx0)) {
	free(vec_data0);
	free(vectors0);
	free(vec_data1);
	free(vectors1);
	free(vec_data0_length);
	free(vec_data1_length);
	return(R_NilValue);		
	}

//Rprintf("Extracting index1\n");
if(get_indices(indices1, vectors1[0], &N1, &v_idx1)) {
	free(vec_data0);
	free(vectors0);
	free(vec_data1);
	free(vectors1);
	free(v_idx0);
	free(vec_data0_length);
	free(vec_data1_length);
	return(R_NilValue);		
	}
	
//Rprintf("Computing key hash\n");

key_hash=calloc(N0, sizeof(*key_hash));
if(key_hash==NULL) {
	free(vec_data0);
	free(vectors0);
	free(vec_data1);
	free(vectors1);
	free(v_idx0);
	free(v_idx1);
	free(vec_data0_length);
	free(vec_data1_length);
	error("Not enough memory");
	return(R_NilValue);
	}

if((err=mvl_hash_indices(N0, v_idx0, key_hash, xlength(data_list0), vectors0, vec_data0, vec_data0_length, LIBMVL_COMPLETE_HASH))!=0) {
	free(vec_data0);
	free(vectors0);
	free(vec_data1);
	free(vectors1);
	free(v_idx0);
	free(v_idx1);
	free(key_hash);
	free(vec_data0_length);
	free(vec_data1_length);
	error("Error hashing key indices %d\n", err);
	return(R_NilValue);
	}
	
// Rprintf("Allocating hash map\n");
hm=mvl_allocate_hash_map(N1);
hm->hash_count=N1;

//Rprintf("Computing data hash\n");
if((err=mvl_hash_indices(N1, v_idx1, hm->hash, xlength(data_list1), vectors1, vec_data1, vec_data1_length, LIBMVL_COMPLETE_HASH))!=0) {
	free(vec_data0);
	free(vectors0);
	free(vec_data1);
	free(vectors1);
	free(v_idx0);
	free(v_idx1);
	free(key_hash);
	free(vec_data0_length);
	free(vec_data1_length);
	mvl_free_hash_map(hm);
	error("Error hashing indices %d\n", err);
	return(R_NilValue);
	}
	
//Rprintf("Computing hash map\n");
mvl_compute_hash_map(hm);

//Rprintf("Estimating match count\n");
pairs_size=mvl_hash_match_count(N0, key_hash, hm);

if(pairs_size>1e9) {
	Rprintf("Expecting %lld matches\n", pairs_size);
	}
	
key_last=calloc(N0, sizeof(*key_last));
key_match_indices=calloc(pairs_size, sizeof(*key_match_indices));
match_indices=calloc(pairs_size, sizeof(*match_indices));

if(key_last==NULL || key_match_indices==NULL || match_indices==NULL) {
	free(vec_data0);
	free(vectors0);
	free(vec_data1);
	free(vectors1);
	free(v_idx0);
	free(v_idx1);
	free(key_hash);
	free(key_last);
	free(key_match_indices);
	free(match_indices);
	free(vec_data0_length);
	free(vec_data1_length);
	mvl_free_hash_map(hm);
	error("Not enough memory");
	return(R_NilValue);
	}

//Rprintf("Finding matches\n");
if((err=mvl_find_matches(N0, v_idx0, xlength(data_list0), vectors0, vec_data0, vec_data0_length, key_hash,
	N1, v_idx1, xlength(data_list1), vectors1, vec_data1, vec_data1_length, hm,
	key_last, pairs_size, key_match_indices, match_indices))) {
	free(vec_data0);
	free(vectors0);
	free(vec_data1);
	free(vectors1);
	free(v_idx0);
	free(v_idx1);
	free(key_hash);
	free(key_last);
	free(key_match_indices);
	free(match_indices);
	free(vec_data0_length);
	free(vec_data1_length);
	mvl_free_hash_map(hm);
	error("Error computing merge plan %d\n", err);
	return(R_NilValue);
	}

// Rprintf("Formating results\n");
	
mvl_free_hash_map(hm);
free(key_hash);
	
ans=PROTECT(allocVector(VECSXP, 3));

obj=PROTECT(allocVector(REALSXP, N0+1));
pd=REAL(obj);
pd[0]=1;

for(i=0;i<N0;i++) pd[i+1]=key_last[i]+1;

SET_VECTOR_ELT(ans, 0, obj);
UNPROTECT(1);

obj=PROTECT(allocVector(REALSXP, key_last[N0-1]));
pd=REAL(obj);

for(i=0;i<key_last[N0-1];i++) pd[i]=key_match_indices[i]+1;

SET_VECTOR_ELT(ans, 1, obj);
UNPROTECT(1);

obj=PROTECT(allocVector(REALSXP, key_last[N0-1]));
pd=REAL(obj);

for(i=0;i<key_last[N0-1];i++) pd[i]=match_indices[i]+1;

SET_VECTOR_ELT(ans, 2, obj);

SEXP names = PROTECT(Rf_allocVector(STRSXP, 3));
SET_STRING_ELT(names, 0, Rf_mkChar("index0"));
SET_STRING_ELT(names, 1, Rf_mkChar("index1"));
SET_STRING_ELT(names, 2, Rf_mkChar("stretches"));
Rf_setAttrib(ans, R_NamesSymbol, names);

free(vec_data0);
free(vectors0);
free(vec_data1);
free(vectors1);
free(vec_data0_length);
free(vec_data1_length);
free(v_idx0);
free(v_idx1);
free(key_last);
free(key_match_indices);
free(match_indices);

UNPROTECT(3);
return(ans);
}

SEXP mvl_xlength_int(SEXP obj)
{
SEXP ans;

ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=xlength(obj);
UNPROTECT(1);
return(ans);
}

SEXP group_vectors(SEXP data_list, SEXP indices)
{
SEXP ans, obj, data;
int err;
double *pd, *fd;

void **vec_data;
LIBMVL_VECTOR **vectors;
LIBMVL_OFFSET64 *v_idx, *vec_data_length;
LIBMVL_OFFSET64 N;
int data_idx;

LIBMVL_OFFSET64 data_offset, i, j, k;

HASH_MAP *hm;

	
if(TYPEOF(data_list)!=VECSXP) {
	error("group_vectors first argument must be a list of data to group");
	return(R_NilValue);
	}


if(xlength(data_list)<1) {
	error("Vector lists should not be empty");
	return(R_NilValue);
	}

if(TYPEOF(indices)!=NILSXP && xlength(indices)<1) {
	error("Nothing to group");
	return(R_NilValue);
	}

//Rprintf("Allocating vectors\n");
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vec_data_length=calloc(xlength(data_list), sizeof(*vec_data_length));
vectors=calloc(xlength(data_list), sizeof(*vectors));
if(vec_data==NULL || vec_data_length==NULL || vectors==NULL) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	error("Not enough memory");
	return(R_NilValue);
	}
	
//Rprintf("Computing data lists\n");
for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vec_data_length);
		free(vectors);
		error("Invalid MVL object in first data list");
		return(R_NilValue);
		}
		
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data_length[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	}
	
//Rprintf("Extracting index\n");
if(get_indices(indices, vectors[0], &N, &v_idx)) {
	free(vec_data);
	free(vectors);
	return(R_NilValue);		
	}
	
hm=mvl_allocate_hash_map(N);
hm->hash_count=N;

//Rprintf("Computing data hash\n");
if((err=mvl_hash_indices(N, v_idx, hm->hash, xlength(data_list), vectors, vec_data, vec_data_length, LIBMVL_COMPLETE_HASH))!=0) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	free(v_idx);
	mvl_free_hash_map(hm);
	error("Error hashing indices %d\n", err);
	return(R_NilValue);
	}
	
//Rprintf("Computing hash map hash_size=%lld hash_map_size=%lld\n", hm->hash_size, hm->hash_map_size);
mvl_compute_hash_map(hm);

//Rprintf("Finding groups\n");
mvl_find_groups(N, v_idx, xlength(data_list), vectors, vec_data, vec_data_length, hm);

ans=PROTECT(allocVector(VECSXP, 2));

obj=PROTECT(allocVector(REALSXP, N));
data=PROTECT(allocVector(REALSXP, hm->first_count+1));

pd=REAL(obj);
fd=REAL(data);
fd[0]=1;

j=0;
for(i=0;i<hm->first_count;i++) {
	k=hm->first[i];
	while(k!=~0LLU) {
		pd[j]=v_idx[k]+1;
		j++;
		k=hm->next[k];
		}
	fd[i+1]=j+1;
	}
	
SET_VECTOR_ELT(ans, 0, data);
SET_VECTOR_ELT(ans, 1, obj);

free(vec_data);
free(vec_data_length);
free(vectors);
free(v_idx);
mvl_free_hash_map(hm);

UNPROTECT(3);
return(ans);
}

SEXP group_lapply(SEXP si, SEXP index, SEXP fn, SEXP env)
{
LIBMVL_OFFSET64 N, Nidx;
SEXP ans, vidx, R_fcall;

double *psi, *pidx, *pidx2;

if(xlength(si)<2) {
	error("stretch index should have length of at least 2");
	return(R_NilValue);
	}
if(!isFunction(fn)) {
	error("third argument must be a function");
	return(R_NilValue);
	}
if(!isEnvironment(env)) {
	error("fourth argument should be an environment");
	return(R_NilValue);
	}
	
N=xlength(si)-1;
psi=REAL(si);

Nidx=xlength(index);
pidx=REAL(index);

ans=PROTECT(allocVector(VECSXP, N));

R_fcall = PROTECT(lang2(fn, R_NilValue));

#if 0
LIBMVL_OFFSET64 stretch_max=1;
for(LIBMVL_OFFSET64 i=0;i<N;i++) {
	LIBMVL_OFFSET64 k=psi[i+1]-psi[i];
	if(k>stretch_max)stretch_max=k;
	}
	
vidx=PROTECT(allocVector(REALSXP, stretch_max));
pidx2=REAL(vidx);
#endif

for(LIBMVL_OFFSET64 i=0;i<N;i++) {
	LIBMVL_OFFSET64 k0, k1;
	k0=psi[i]-1;
	k1=psi[i+1]-1;
	if(k1<=k0)continue;
	if(k0 >= Nidx || k1>Nidx)continue;
	//SETLENGTH(vidx, k1-k0);

	vidx=PROTECT(allocVector(REALSXP, k1-k0));
	pidx2=REAL(vidx);
	
	for(LIBMVL_OFFSET64 j=k0;j<k1;j++) {
		pidx2[j-k0]=pidx[j];
		}
	SETCADR(R_fcall, vidx);
	SET_VECTOR_ELT(ans, i, PROTECT(eval(R_fcall, env)));
	UNPROTECT(2);
	}

UNPROTECT(2);
return(ans);
}


SEXP compute_repeats(SEXP data_list)
{
int data_idx;
LIBMVL_OFFSET64 data_offset;

void **vec_data;
LIBMVL_OFFSET64 *vec_data_length;
LIBMVL_VECTOR **vectors;
double *dans;

LIBMVL_PARTITION el;

SEXP ans;
	

if(TYPEOF(data_list)!=VECSXP) {
	error("compute_repeats first argument must be a list of data to sort");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	error("No hashes to compute");
	return(R_NilValue);
	}
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vec_data_length=calloc(xlength(data_list), sizeof(*vec_data_length));
vectors=calloc(xlength(data_list), sizeof(*vectors));
if(vec_data==NULL || vec_data_length==NULL || vectors==NULL) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	error("Not enough memory");
	return(R_NilValue);
	}

for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vec_data_length);
		free(vectors);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
		
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data_length[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	}

memset(&el, 0, sizeof(el));
mvl_find_repeats(&el, xlength(data_list), vectors, vec_data, vec_data_length);

ans=PROTECT(allocVector(REALSXP, el.count+1));
dans=REAL(ans);

for(LIBMVL_OFFSET64 i=0;i<=el.count;i++) dans[i]=el.offset[i]+1;

mvl_free_partition_arrays(&el);
free(vec_data);
free(vec_data_length);
free(vectors);
	
UNPROTECT(1);

return(ans);	
}

SEXP write_extent_index(SEXP idx0, SEXP data_list)
{
int idx, data_idx;
LIBMVL_OFFSET64 data_offset;

void **vec_data;
LIBMVL_VECTOR **vectors;
LIBMVL_OFFSET64 offset, *vec_data_length;
double *doffset=(double *)&offset;

LIBMVL_EXTENT_INDEX ei;

SEXP ans, class;
	
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("write_extent_index first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}


if(TYPEOF(data_list)!=VECSXP) {
	error("compute_extent_index second argument must be a list of data to index");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	error("No vectors to index");
	return(R_NilValue);
	}
	
vec_data=calloc(xlength(data_list), sizeof(*vec_data));
vec_data_length=calloc(xlength(data_list), sizeof(*vec_data_length));
vectors=calloc(xlength(data_list), sizeof(*vectors));
if(vec_data==NULL || vectors==NULL) {
	free(vec_data);
	free(vec_data_length);
	free(vectors);
	error("Not enough memory");
	return(R_NilValue);
	}

for(LIBMVL_OFFSET64 k=0;k<xlength(data_list);k++) {
	decode_mvl_object(PROTECT(VECTOR_ELT(data_list, k)), &data_idx, &data_offset);
	UNPROTECT(1);
	vectors[k]=get_mvl_vector(data_idx, data_offset);
	
	if(vectors[k]==NULL) {
		free(vec_data);
		free(vec_data_length);
		free(vectors);
		error("Invalid MVL object in data list");
		return(R_NilValue);
		}
		
	vec_data[k]=MVL_CONTEXT_DATA(libraries[data_idx].ctx);
	vec_data_length[k]=MVL_CONTEXT_DATA_SIZE(libraries[data_idx].ctx);
	}

mvl_init_extent_index(&ei);
mvl_compute_extent_index(&ei, xlength(data_list), vectors, vec_data, vec_data_length);
offset=mvl_write_extent_index(libraries[idx].ctx, &ei);

mvl_free_extent_index_arrays(&ei);

free(vec_data);
free(vec_data_length);
free(vectors);
	
ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);

return(ans);	
}

SEXP extent_index_lapply(SEXP extent_index0, SEXP data_list, SEXP fn, SEXP env)
{
LIBMVL_OFFSET64 data_offset, index_offset, Nv, indices_free, *hash, k;
int data_idx, index_idx, err;
LIBMVL_VECTOR *vec;
SEXP ans, sa, R_fcall, tmp;
double *pd;
LIBMVL_EXTENT_INDEX ei;
LIBMVL_EXTENT_LIST el;

if(TYPEOF(data_list)!=VECSXP) {
	error("Second argument should be a list (or data frame) of vectors to query");
	return(R_NilValue);
	}
	
decode_mvl_object(extent_index0, &index_idx, &index_offset);

if(index_idx<0) {
	error("extent index is not an MVL OBJECT");
	return(R_NilValue);
	}

mvl_init_extent_index(&ei);

if((err=mvl_load_extent_index(libraries[index_idx].ctx, MVL_CONTEXT_DATA(libraries[index_idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[index_idx].ctx), index_offset, &ei))!=0) {
	error("Error accessing extent index (%d): %s", err, mvl_strerror(libraries[index_idx].ctx));
	return(R_NilValue);
	}

if(xlength(data_list)!=ei.hash_map.vec_count) {
	mvl_free_extent_index_arrays(&ei);
	error("Number of vectors (columns) does not match - original index used %lld vectors", ei.hash_map.vec_count);
	return(R_NilValue);
	}
	
switch(TYPEOF(VECTOR_ELT(data_list, 0))) {
	case REALSXP:
	case INTSXP:
	case STRSXP:
		Nv=xlength(VECTOR_ELT(data_list, 0));
		break;
	case VECSXP:
		decode_mvl_object(PROTECT(VECTOR_ELT(data_list, 0)), &data_idx, &data_offset);
		UNPROTECT(1);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			mvl_free_extent_list_arrays(&el);
			error("Not an MVL object");
			return(R_NilValue);
			}
		Nv=mvl_vector_length(vec);
		if(mvl_vector_type(vec)==LIBMVL_PACKED_LIST64)Nv--;
		break;
	default:
		mvl_free_extent_index_arrays(&ei);
		error("Cannot handle R vector of type %d", TYPEOF(VECTOR_ELT(data_list, 0)));
		return(R_NilValue);
		break;
	}
	

hash=calloc(Nv, sizeof(*hash));

if(hash==NULL) {
	mvl_free_extent_index_arrays(&ei);
	error("Out of memory");
	return(R_NilValue);	
	}

for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=MVL_SEED_HASH_VALUE;

for(LIBMVL_OFFSET64 i=0;i<xlength(data_list);i++) {
	if(hash_vector_range(PROTECT(VECTOR_ELT(data_list, i)), 0, Nv, ei.hash_map.vec_types[i], hash)) {
		UNPROTECT(1);
		return(R_NilValue);
		}
	UNPROTECT(1);
	}
	
for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=mvl_randomize_bits64(hash[i]);
	
ans=PROTECT(allocVector(VECSXP, Nv));	

R_fcall = PROTECT(lang3(fn, R_NilValue, R_NilValue));
	
mvl_init_extent_list(&el);

for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	mvl_empty_extent_list(&el);
	mvl_get_extents(&ei, hash[i], &el);
	
	indices_free=0;
	
	for(LIBMVL_OFFSET64 j=0;j<el.count;j++)indices_free+=el.stop[j]-el.start[j];
	
	if(indices_free<1)continue;
	
	sa=PROTECT(allocVector(REALSXP, indices_free));
	pd=REAL(sa);
	
	k=0;
	for(LIBMVL_OFFSET64 j=0;j<el.count;j++) {
		for(LIBMVL_OFFSET64 m=el.start[j]; m<el.stop[j];m++,k++)
			pd[k]=m+1;
		}
	

	SETCADR(R_fcall, ScalarReal(i+1));
	SETCADDR(R_fcall, sa);
//	fprintf(stderr, "%lld %d %d %d (a)\n", i, MAYBE_REFERENCED(sa), -1, -1);
	tmp=PROTECT(eval(R_fcall, env));
//	if(MAYBE_REFERENCED(tmp))tmp=duplicate(tmp);
//	fprintf(stderr, "%lld %d %d %d (b)\n", i, MAYBE_REFERENCED(sa), -1, MAYBE_REFERENCED(tmp));

	SET_VECTOR_ELT(ans, i, tmp);
	UNPROTECT(2);
	}
	
mvl_free_extent_list_arrays(&el);
	
free(hash);

UNPROTECT(2);
return(ans);
}

SEXP extent_index_matches(SEXP extent_index0, SEXP data_list)
{
LIBMVL_OFFSET64 data_offset, index_offset, Nv, indices_free, *hash, k;
int data_idx, index_idx, err;
LIBMVL_VECTOR *vec;
SEXP ans;
LIBMVL_EXTENT_INDEX ei;
LIBMVL_EXTENT_LIST el;

if(TYPEOF(data_list)!=VECSXP) {
	error("Second argument should be a list (or data frame) of vectors to query");
	return(R_NilValue);
	}
	
decode_mvl_object(extent_index0, &index_idx, &index_offset);

if(index_idx<0) {
	error("extent index is not an MVL OBJECT");
	return(R_NilValue);
	}

mvl_init_extent_index(&ei);

if((err=mvl_load_extent_index(libraries[index_idx].ctx, MVL_CONTEXT_DATA(libraries[index_idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[index_idx].ctx), index_offset, &ei))!=0) {
	error("Error accessing extent index (%d): %s", err, mvl_strerror(libraries[index_idx].ctx));
	return(R_NilValue);
	}

if(xlength(data_list)!=ei.hash_map.vec_count) {
	mvl_free_extent_index_arrays(&ei);
	error("Number of vectors (columns) does not match - original index used %lld vectors", ei.hash_map.vec_count);
	return(R_NilValue);
	}
	
switch(TYPEOF(VECTOR_ELT(data_list, 0))) {
	case REALSXP:
	case INTSXP:
	case STRSXP:
		Nv=xlength(VECTOR_ELT(data_list, 0));
		break;
	case VECSXP:
		decode_mvl_object(PROTECT(VECTOR_ELT(data_list, 0)), &data_idx, &data_offset);
		UNPROTECT(1);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			mvl_free_extent_list_arrays(&el);
			error("Not an MVL object");
			return(R_NilValue);
			}
		Nv=mvl_vector_length(vec);
		if(mvl_vector_type(vec)==LIBMVL_PACKED_LIST64)Nv--;
		break;
	default:
		mvl_free_extent_index_arrays(&ei);
		error("Cannot handle R vector of type %d", TYPEOF(VECTOR_ELT(data_list, 0)));
		return(R_NilValue);
		break;
	}
	

hash=calloc(Nv, sizeof(*hash));

if(hash==NULL) {
	mvl_free_extent_index_arrays(&ei);
	error("Out of memory");
	return(R_NilValue);	
	}

for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=MVL_SEED_HASH_VALUE;

for(LIBMVL_OFFSET64 i=0;i<xlength(data_list);i++) {
	if(hash_vector_range(PROTECT(VECTOR_ELT(data_list, i)), 0, Nv, ei.hash_map.vec_types[i], hash)) {
		UNPROTECT(1);
		return(R_NilValue);
		}
	UNPROTECT(1);
	}
	
for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=mvl_randomize_bits64(hash[i]);

LIBMVL_OFFSET64 total_matches=0;
mvl_init_extent_list(&el);

for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	mvl_empty_extent_list(&el);
	mvl_get_extents(&ei, hash[i], &el);
	
	indices_free=0;
	
	for(LIBMVL_OFFSET64 j=0;j<el.count;j++)indices_free+=el.stop[j]-el.start[j];

	if(indices_free<1)indices_free=1; /* Reserve slot for NA */
	
	total_matches+=indices_free;
	}

ans=PROTECT(allocVector(VECSXP, 3));	
SEXP query_index=PROTECT(allocVector(REALSXP, total_matches));
SEXP match_index=PROTECT(allocVector(REALSXP, total_matches));
SEXP stretch_index=PROTECT(allocVector(REALSXP, Nv+1));

SET_VECTOR_ELT(ans, 0, query_index);
SET_VECTOR_ELT(ans, 1, match_index);
SET_VECTOR_ELT(ans, 2, stretch_index);

double *qi=REAL(query_index);
double *mi=REAL(match_index);
double *si=REAL(stretch_index);

LIBMVL_OFFSET64 qi_idx=0, si_idx=1;
si[0]=1;
	
for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	mvl_empty_extent_list(&el);
	mvl_get_extents(&ei, hash[i], &el);
	
	LIBMVL_OFFSET64 matches=0;
	
	for(LIBMVL_OFFSET64 j=0;j<el.count;j++) {
		for(LIBMVL_OFFSET64 m=el.start[j]; m<el.stop[j];m++,k++) {
			qi[qi_idx]=i+1;
			mi[qi_idx]=m+1;
			qi_idx++;
			matches++;
			}
		}
	if(matches<1) {
		qi[qi_idx]=i+1;
		mi[qi_idx]=NA_REAL;
		qi_idx++;
		}
	si[si_idx]=qi_idx+1;
	si_idx++;	
	}

if(qi_idx!=total_matches || si_idx!=Nv+1) {
	mvl_free_extent_list_arrays(&el);
	free(hash);
	error("Internal error %lld vs %lld or %lld vs %lld\n", qi_idx, total_matches, si_idx, Nv+1);	
	}

mvl_free_extent_list_arrays(&el);
	
free(hash);

SEXP names = PROTECT(Rf_allocVector(STRSXP, 3));
SET_STRING_ELT(names, 0, Rf_mkChar("index0"));
SET_STRING_ELT(names, 1, Rf_mkChar("index1"));
SET_STRING_ELT(names, 2, Rf_mkChar("stretches"));
Rf_setAttrib(ans, R_NamesSymbol, names);

UNPROTECT(5);
return(ans);
}

SEXP extent_index_scan(SEXP extent_index0, SEXP fn, SEXP env)
{
LIBMVL_OFFSET64 index_offset, Nv, indices_free, k;
int index_idx, err;
SEXP ans, sa, R_fcall, tmp;
double *pd;
LIBMVL_EXTENT_INDEX ei;
LIBMVL_EXTENT_LIST el;

decode_mvl_object(extent_index0, &index_idx, &index_offset);

mvl_init_extent_index(&ei);

if((err=mvl_load_extent_index(libraries[index_idx].ctx, MVL_CONTEXT_DATA(libraries[index_idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[index_idx].ctx), index_offset, &ei))!=0) {
	error("Error accessing extent index (%d): %s", err, mvl_strerror(libraries[index_idx].ctx));
	return(R_NilValue);
	}


Nv=ei.hash_map.hash_count;

	
ans=PROTECT(allocVector(VECSXP, Nv));	

R_fcall = PROTECT(lang3(fn, R_NilValue, R_NilValue));
	
mvl_init_extent_list(&el);

for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	mvl_empty_extent_list(&el);
	mvl_get_extents(&ei, ei.hash_map.hash[i], &el);
	
	indices_free=0;
	
	for(LIBMVL_OFFSET64 j=0;j<el.count;j++)indices_free+=el.stop[j]-el.start[j];
	
	if(indices_free<1)continue;
	
	sa=PROTECT(allocVector(REALSXP, indices_free));
	pd=REAL(sa);
	
	k=0;
	for(LIBMVL_OFFSET64 j=0;j<el.count;j++) {
		for(LIBMVL_OFFSET64 m=el.start[j]; m<el.stop[j];m++,k++)
			pd[k]=m+1;
		}
	

	SETCADR(R_fcall, ScalarReal(i+1));
	SETCADDR(R_fcall, sa);
//	fprintf(stderr, "%lld %d %d %d (a)\n", i, MAYBE_REFERENCED(sa), -1, -1);
	tmp=PROTECT(eval(R_fcall, env));
//	if(MAYBE_REFERENCED(tmp))tmp=duplicate(tmp);
//	fprintf(stderr, "%lld %d %d %d (b)\n", i, MAYBE_REFERENCED(sa), -1, MAYBE_REFERENCED(tmp));

	SET_VECTOR_ELT(ans, i, tmp);
	UNPROTECT(2);
	}
	
mvl_free_extent_list_arrays(&el);
mvl_free_extent_index_arrays(&ei);
	
UNPROTECT(2);
return(ans);
}

LIBMVL_OFFSET64 rmvl_int2hash(long long int x)
{
return(((LIBMVL_OFFSET64 *)&x)[0]);
}

SEXP write_sorted_hash_map_index(SEXP idx0, SEXP data_list, SEXP do_hash0)
{
int idx, data_idx;
LIBMVL_OFFSET64 data_offset;

LIBMVL_OFFSET64 offset;
double *doffset=(double *)&offset;

SEXP ans, class;
	
if(length(idx0)!=1 || TYPEOF(idx0)!=INTSXP) {
	error("write_sorted_hash_map_index first argument must be a single integer");
	return(R_NilValue);
	}
idx=INTEGER(idx0)[0];
if(idx<0 || idx>=libraries_free) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].ctx==NULL) {
	error("invalid MVL handle");
	return(R_NilValue);
	}
if(libraries[idx].f==NULL) {
	error("library not open for writing");
	return(R_NilValue);
	}
if(mvl_get_error(libraries[idx].ctx)!=0) {
	error("library has error status %d: %s", mvl_get_error(libraries[idx].ctx), mvl_strerror(libraries[idx].ctx));
	return(R_NilValue);
	}

if(TYPEOF(data_list)!=VECSXP) {
	error("compute_extent_index second argument must be a list of data to index");
	return(R_NilValue);
	}

if(xlength(data_list)<1) {
	error("No vectors to index");
	return(R_NilValue);
	}

if(xlength(do_hash0)!=1) {
	error("Invalid length=%lld of do_hash flag", xlength(do_hash0));
	return(R_NilValue);	
	}

int do_hash=0;
switch(TYPEOF(do_hash0)) {
	case INTSXP:
		do_hash=INTEGER_ELT(do_hash0, 0);
		if(do_hash==NA_INTEGER) {
			error("do_hash flag should not be NA");
			return(R_NilValue);			
			}
		break;
	case LGLSXP:
		do_hash=LOGICAL_ELT(do_hash0, 0);
		if(do_hash==NA_LOGICAL) {
			error("do_hash flag should not be NA");
			return(R_NilValue);			
			}
		break;

	default:
		error("Invalid type of do_hash flag");
		return(R_NilValue);
		break; /* Appease all static checkers */
	}


LIBMVL_OFFSET64 Nv=0;
	
switch(TYPEOF(VECTOR_ELT(data_list, 0))) {
	case REALSXP:
	case INTSXP:
	case STRSXP:
		Nv=xlength(VECTOR_ELT(data_list, 0));
		break;
	case VECSXP:
		decode_mvl_object(PROTECT(VECTOR_ELT(data_list, 0)), &data_idx, &data_offset);
		UNPROTECT(1);
		LIBMVL_VECTOR * vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			error("Not an MVL object");
			return(R_NilValue);
			}
		Nv=mvl_vector_nentries(vec);
		break;
	default:
		error("Cannot handle R vector of type %d", TYPEOF(VECTOR_ELT(data_list, 0)));
		return(R_NilValue);
		break;
	}

int *vec_types=calloc(xlength(data_list), sizeof(*vec_types));
if(vec_types==NULL) {
	error("Out of memory");
	return(R_NilValue);	
	}

LIBMVL_OFFSET64 *hash=calloc(Nv, sizeof(*hash));
if(hash==NULL) {
	free(vec_types);
	error("Out of memory while allocating %llu items of size %llu", Nv, sizeof(*hash));
	return(R_NilValue);	
	}

if(do_hash) {
	for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=MVL_SEED_HASH_VALUE;
	
	for(LIBMVL_OFFSET64 i=0;i<xlength(data_list);i++) {
		SEXP v0=PROTECT(VECTOR_ELT(data_list, i));
		if(hash_vector_range(v0, 0, Nv, -1, hash)) {
			free(vec_types);
			free(hash);
			UNPROTECT(1);
			return(R_NilValue);
			}
		switch(TYPEOF(v0)) {
			case REALSXP:
				vec_types[i]=LIBMVL_VECTOR_DOUBLE;
				break;
			case INTSXP:
				vec_types[i]=LIBMVL_VECTOR_INT64;
				break;
			case STRSXP:
				vec_types[i]=LIBMVL_PACKED_LIST64;
				break;
			case VECSXP:
				decode_mvl_object(v0, &data_idx, &data_offset);
				LIBMVL_VECTOR * vec=get_mvl_vector(data_idx, data_offset);
				if(vec==NULL) {
					free(hash);
					free(vec_types);
					UNPROTECT(1);
					error("Not an MVL object");
					return(R_NilValue);
					}
				vec_types[i]=mvl_vector_type(vec);
				break;
			default:
				free(hash);
				free(vec_types);
				error("Cannot handle R vector of type %d", TYPEOF(v0));
				return(R_NilValue);
				break;			
			}
		UNPROTECT(1);
		}
		
	for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=mvl_randomize_bits64(hash[i]);
	} else {
	if(xlength(data_list)!=1) {
		free(hash);
		free(vec_types);
		error("Can only key on one vector when not using hash");
		}

	SEXP v0=PROTECT(VECTOR_ELT(data_list, 0));
	switch(TYPEOF(v0)) {
		case REALSXP: {
			double *pd=REAL(v0);
			for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
				if(!isfinite(pd[i]) || pd[i]==NA_REAL)hash[i]=~0;
					else
					hash[i]=rmvl_int2hash(pd[i]);
				}
			vec_types[0]=LIBMVL_VECTOR_INT64;
			break;
			}
		case INTSXP: {
			int *pi=INTEGER(v0);
			for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
				hash[i]=rmvl_int2hash(pi[i]);
				}
			vec_types[0]=LIBMVL_VECTOR_INT64;
			break;
			}
		case VECSXP: {
			decode_mvl_object(v0, &data_idx, &data_offset);
			LIBMVL_VECTOR * vec=get_mvl_vector(data_idx, data_offset);
			if(vec==NULL) {
				free(hash);
				free(vec_types);
				UNPROTECT(1);
				error("Not an MVL object");
				return(R_NilValue);
				}
			switch(mvl_vector_type(vec)) {
				case LIBMVL_VECTOR_INT32: {
					int *pi=mvl_vector_data_int32(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pi[i]);
						}
					vec_types[0]=LIBMVL_VECTOR_INT64;
					break;
					}
				case LIBMVL_VECTOR_INT64: {
					long long int *pi=mvl_vector_data_int64(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pi[i]);
						}
					vec_types[0]=LIBMVL_VECTOR_INT64;
					break;
					}
				case LIBMVL_VECTOR_DOUBLE: {
					double *pd=mvl_vector_data_double(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pd[i]);
						}
					vec_types[0]=LIBMVL_VECTOR_INT64;
					break;
					}
				default:
					free(hash);
					free(vec_types);
					UNPROTECT(1);
					error("Cannot handle MVL vector of type %d", mvl_vector_type(vec));
					return(R_NilValue);
					break;
				}
			break;
			}
		default:
			free(hash);
			free(vec_types);
			UNPROTECT(1);
			error("Cannot handle R vector of type %d, expected hash value", TYPEOF(v0));
			return(R_NilValue);
			break;
		}
	UNPROTECT(1);
	}

int index_bits=1;
while((1LLU<<index_bits)<Nv)index_bits++;

/* We pick key_bits to be just smaller than index_bits in order to save memory
 * The expectation is that for sufficiently random index this will create stretches
 *  of a few consecutive entries that will be loaded together in one memory transaction
 *  and thus can be checked with minimal overhead.
 */
int key_bits=index_bits-1;
if(key_bits<1)key_bits=1;

int check_bits=64-key_bits;
if(check_bits+index_bits>64)check_bits=64-index_bits;

//fprintf(stderr, "Computing sorted hash map with index_bits=%d key_bits=%d check_bits=%d N=%llu\n", index_bits, key_bits, check_bits, Nv);

LIBMVL_SORTED_HASH_MAP *shm=mvl_compute_sorted_hash_map_in_memory(Nv, hash, key_bits, check_bits);
if(shm==NULL) {
	free(hash);
	error("Out of memory");
	return(R_NilValue);	
	}

if(do_hash)shm->flags|=MVL_INDEX_FLAG_USING_HASH;
shm->vec_count=xlength(data_list);
shm->vec_types=vec_types;

//fprintf(stderr, "Writing sorted hash map\n");

offset=mvl_write_sorted_hash_map_index(libraries[idx].ctx, shm);

mvl_free_sorted_hash_map(shm);
free(hash);
free(vec_types);
	
ans=PROTECT(allocVector(REALSXP, 1));
REAL(ans)[0]=*doffset;

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
classgets(ans, class);
UNPROTECT(2);

return(ans);	
}

SEXP sorted_hash_map_index_lapply(SEXP index0, SEXP data_list, SEXP fn, SEXP env)
{
LIBMVL_OFFSET64 data_offset, index_offset, Nv, indices_free, *hash, k;
int data_idx, index_idx, err;
LIBMVL_VECTOR *vec;
SEXP ans, sa, R_fcall, tmp;
double *pd;
LIBMVL_SORTED_HASH_MAP shm;

if(xlength(data_list)<1) {
	error("No index vectors");
	return(R_NilValue);
	}

if(TYPEOF(data_list)!=VECSXP) {
	error("Second argument should be a list (or data frame) of vectors to query");
	return(R_NilValue);
	}
	
decode_mvl_object(index0, &index_idx, &index_offset);

if(index_idx<0) {
	error("sorted hash map index is not an MVL OBJECT");
	return(R_NilValue);
	}

memset(&shm, 0, sizeof(shm));

if((err=mvl_load_sorted_hash_map_index(libraries[index_idx].ctx, MVL_CONTEXT_DATA(libraries[index_idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[index_idx].ctx), index_offset, &shm))!=0) {
	error("Error accessing sorted hash map index (%d): %s", err, mvl_strerror(libraries[index_idx].ctx));
	return(R_NilValue);
	}

if(xlength(data_list)!=shm.vec_count) {
	mvl_free_sorted_hash_map(&shm);
	error("Number of vectors (columns) does not match - original index used %lld vectors", shm.vec_count);
	return(R_NilValue);
	}

switch(TYPEOF(VECTOR_ELT(data_list, 0))) {
	case REALSXP:
	case INTSXP:
	case STRSXP:
		Nv=xlength(VECTOR_ELT(data_list, 0));
		break;
	case VECSXP:
		decode_mvl_object(PROTECT(VECTOR_ELT(data_list, 0)), &data_idx, &data_offset);
		UNPROTECT(1);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			mvl_free_sorted_hash_map(&shm);
			error("Not an MVL object");
			return(R_NilValue);
			}
		Nv=mvl_vector_length(vec);
		if(mvl_vector_type(vec)==LIBMVL_PACKED_LIST64)Nv--;
		break;
	default:
		mvl_free_sorted_hash_map(&shm);
		error("Cannot handle R vector of type %d", TYPEOF(VECTOR_ELT(data_list, 0)));
		return(R_NilValue);
		break;
	}
	

hash=calloc(Nv, sizeof(*hash));

if(hash==NULL) {
	mvl_free_sorted_hash_map(&shm);
	error("Out of memory");
	return(R_NilValue);	
	}

if(shm.flags & MVL_INDEX_FLAG_USING_HASH) {
	for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=MVL_SEED_HASH_VALUE;
	
	for(LIBMVL_OFFSET64 i=0;i<xlength(data_list);i++) {
		int expected_type=-1;
		if(i<shm.vec_count && shm.vec_types!=NULL)expected_type=shm.vec_types[i];
		
		if(hash_vector_range(PROTECT(VECTOR_ELT(data_list, i)), 0, Nv, expected_type, hash)) {
			UNPROTECT(1);
			return(R_NilValue);
			}
		UNPROTECT(1);
		}
		
	for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=mvl_randomize_bits64(hash[i]);
	} else {
	if(xlength(data_list)!=1) {
		free(hash);
		error("Can only key on one vector when not using hash");
		}

	SEXP v0=PROTECT(VECTOR_ELT(data_list, 0));
	switch(TYPEOF(v0)) {
		case REALSXP: {
			double *pd=REAL(v0);
			for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
				if(!isfinite(pd[i]) || pd[i]==NA_REAL)hash[i]=~0;
					else
					hash[i]=rmvl_int2hash(pd[i]);
				}
			break;
			}
		case INTSXP: {
			int *pi=INTEGER(v0);
			for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
				hash[i]=rmvl_int2hash(pi[i]);
				}
			break;
			}
		case VECSXP: {
			decode_mvl_object(v0, &data_idx, &data_offset);
			LIBMVL_VECTOR * vec=get_mvl_vector(data_idx, data_offset);
			if(vec==NULL) {
				free(hash);
				error("Not an MVL object");
				return(R_NilValue);
				}
			switch(mvl_vector_type(vec)) {
				case LIBMVL_VECTOR_INT32: {
					int *pi=mvl_vector_data_int32(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pi[i]);
						}
					break;
					}
				case LIBMVL_VECTOR_INT64: {
					long long int *pi=mvl_vector_data_int64(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pi[i]);
						}
					break;
					}
				case LIBMVL_VECTOR_DOUBLE: {
					double *pd=mvl_vector_data_double(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pd[i]);
						}
					break;
					}
				default:
					free(hash);
					error("Cannot handle MVL vector of type %d", mvl_vector_type(vec));
					return(R_NilValue);
					break;
				}
			break;
			}
		default:
			free(hash);
			UNPROTECT(1);
			error("Cannot handle R vector of type %d, expected hash value", TYPEOF(v0));
			return(R_NilValue);
			break;
		}
	UNPROTECT(1);
	}
	
ans=PROTECT(allocVector(VECSXP, Nv));	

R_fcall = PROTECT(lang3(fn, R_NilValue, R_NilValue));

LIBMVL_OFFSET64 check_mask=((1LLU<<shm.check_bits)-1);
LIBMVL_OFFSET64 index_mask=((1LLU<<shm.index_bits)-1);
LIBMVL_OFFSET64 key_mask=((1LLU<<shm.key_bits)-1);

for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	
	indices_free=0;

	LIBMVL_OFFSET64 key=hash[i] & key_mask;
	LIBMVL_OFFSET64 check=((hash[i])>>shm.key_bits) & check_mask;
	for(LIBMVL_OFFSET64 j=shm.key_map[key]; j<shm.key_map[key+1];j++) {
		LIBMVL_OFFSET64 idx0=shm.indices[j];
		if(((idx0>>shm.index_bits) & check_mask)!=check)continue;
		indices_free++;
		}
	
	
	if(indices_free<1)continue;
	
	sa=PROTECT(allocVector(REALSXP, indices_free));
	pd=REAL(sa);

	k=0;
	for(LIBMVL_OFFSET64 j=shm.key_map[key]; j<shm.key_map[key+1];j++) {
		LIBMVL_OFFSET64 idx0=shm.indices[j];
		if(((idx0>>shm.index_bits) & check_mask)!=check)continue;
		LIBMVL_OFFSET64 idx1=idx0 & index_mask;
		pd[k]=idx1+1;
		k++;
		}
	
	if(k!=indices_free) {
		mvl_free_sorted_hash_map(&shm);
		free(hash);
		UNPROTECT(3);
		error("Internal error k=%lld indices_free=%lld", k, indices_free);
		return(R_NilValue);
		}

	SETCADR(R_fcall, ScalarReal(i+1));
	SETCADDR(R_fcall, sa);
//	fprintf(stderr, "%lld %d %d %d (a)\n", i, MAYBE_REFERENCED(sa), -1, -1);
	tmp=PROTECT(eval(R_fcall, env));
//	if(MAYBE_REFERENCED(tmp))tmp=duplicate(tmp);
//	fprintf(stderr, "%lld %d %d %d (b)\n", i, MAYBE_REFERENCED(sa), -1, MAYBE_REFERENCED(tmp));

	SET_VECTOR_ELT(ans, i, tmp);
	UNPROTECT(2);
	}
	
mvl_free_sorted_hash_map(&shm);
	
free(hash);

UNPROTECT(2);
return(ans);
}

SEXP sorted_hash_map_index_matches(SEXP index0, SEXP data_list)
{
LIBMVL_OFFSET64 data_offset, index_offset, Nv, *hash;
int data_idx, index_idx, err;
LIBMVL_VECTOR *vec;
SEXP ans;
LIBMVL_SORTED_HASH_MAP shm;

if(xlength(data_list)<1) {
	error("No index vectors");
	return(R_NilValue);
	}

if(TYPEOF(data_list)!=VECSXP) {
	error("Second argument should be a list (or data frame) of vectors to query");
	return(R_NilValue);
	}
	
decode_mvl_object(index0, &index_idx, &index_offset);

if(index_idx<0) {
	error("sorted hash map index is not an MVL OBJECT");
	return(R_NilValue);
	}

memset(&shm, 0, sizeof(shm));

if((err=mvl_load_sorted_hash_map_index(libraries[index_idx].ctx, MVL_CONTEXT_DATA(libraries[index_idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[index_idx].ctx), index_offset, &shm))!=0) {
	error("Error accessing sorted hash map index (%d): %s", err, mvl_strerror(libraries[index_idx].ctx));
	return(R_NilValue);
	}

if(xlength(data_list)!=shm.vec_count) {
	mvl_free_sorted_hash_map(&shm);
	error("Number of vectors (columns) does not match - original index used %lld vectors", shm.vec_count);
	return(R_NilValue);
	}

switch(TYPEOF(VECTOR_ELT(data_list, 0))) {
	case REALSXP:
	case INTSXP:
	case STRSXP:
		Nv=xlength(VECTOR_ELT(data_list, 0));
		break;
	case VECSXP:
		decode_mvl_object(PROTECT(VECTOR_ELT(data_list, 0)), &data_idx, &data_offset);
		UNPROTECT(1);
		vec=get_mvl_vector(data_idx, data_offset);
		if(vec==NULL) {
			mvl_free_sorted_hash_map(&shm);
			error("Not an MVL object");
			return(R_NilValue);
			}
		Nv=mvl_vector_nentries(vec);
		break;
	default:
		mvl_free_sorted_hash_map(&shm);
		error("Cannot handle R vector of type %d", TYPEOF(VECTOR_ELT(data_list, 0)));
		return(R_NilValue);
		break;
	}
	

hash=calloc(Nv, sizeof(*hash));

if(hash==NULL) {
	mvl_free_sorted_hash_map(&shm);
	error("Out of memory");
	return(R_NilValue);	
	}

if(shm.flags & MVL_INDEX_FLAG_USING_HASH) {
	for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=MVL_SEED_HASH_VALUE;
	
	for(LIBMVL_OFFSET64 i=0;i<xlength(data_list);i++) {
		int expected_type=-1;
		if(i<shm.vec_count && shm.vec_types!=NULL)expected_type=shm.vec_types[i];
		
		if(hash_vector_range(PROTECT(VECTOR_ELT(data_list, i)), 0, Nv, expected_type, hash)) {
			mvl_free_sorted_hash_map(&shm);
			free(hash);
			UNPROTECT(1);
			return(R_NilValue);
			}
		UNPROTECT(1);
		}
		
	for(LIBMVL_OFFSET64 i=0;i<Nv;i++)hash[i]=mvl_randomize_bits64(hash[i]);
	} else {
	if(xlength(data_list)!=1) {
		free(hash);
		error("Can only key on one vector when not using hash");
		}

	SEXP v0=PROTECT(VECTOR_ELT(data_list, 0));
	switch(TYPEOF(v0)) {
		case REALSXP: {
			double *pd=REAL(v0);
			for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
				if(!isfinite(pd[i]) || pd[i]==NA_REAL)hash[i]=~0;
					else
					hash[i]=rmvl_int2hash(pd[i]);
				}
			break;
			}
		case INTSXP: {
			int *pi=INTEGER(v0);
			for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
				hash[i]=rmvl_int2hash(pi[i]);
				}
			break;
			}
		case VECSXP: {
			decode_mvl_object(v0, &data_idx, &data_offset);
			LIBMVL_VECTOR * vec=get_mvl_vector(data_idx, data_offset);
			if(vec==NULL) {
				free(hash);
				error("Not an MVL object");
				return(R_NilValue);
				}
			switch(mvl_vector_type(vec)) {
				case LIBMVL_VECTOR_INT32: {
					int *pi=mvl_vector_data_int32(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pi[i]);
						}
					break;
					}
				case LIBMVL_VECTOR_INT64: {
					long long int *pi=mvl_vector_data_int64(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pi[i]);
						}
					break;
					}
				case LIBMVL_VECTOR_DOUBLE: {
					double *pd=mvl_vector_data_double(vec);
					for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
						hash[i]=rmvl_int2hash(pd[i]);
						}
					break;
					}
				default:
					free(hash);
					error("Cannot handle MVL vector of type %d", mvl_vector_type(vec));
					return(R_NilValue);
					break;
				}
			break;
			}
		default:
			free(hash);
			UNPROTECT(1);
			error("Cannot handle R vector of type %d, expected hash value", TYPEOF(v0));
			return(R_NilValue);
			break;
		}
	UNPROTECT(1);
	}
	
LIBMVL_OFFSET64 total_matches=0;
LIBMVL_OFFSET64 check_mask=((1LLU<<shm.check_bits)-1);
LIBMVL_OFFSET64 index_mask=((1LLU<<shm.index_bits)-1);
LIBMVL_OFFSET64 key_mask=((1LLU<<shm.key_bits)-1);

for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	
	LIBMVL_OFFSET64 key=hash[i] & key_mask;
	LIBMVL_OFFSET64 check=((hash[i])>>shm.key_bits) & check_mask;
	LIBMVL_OFFSET64 matches=0;
	for(LIBMVL_OFFSET64 j=shm.key_map[key]; j<shm.key_map[key+1];j++) {
		LIBMVL_OFFSET64 idx0=shm.indices[j];
		if(((idx0>>shm.index_bits) & check_mask)!=check)continue;
		matches++;
		}
	if(matches<1)matches=1;
	total_matches+=matches;
	}

ans=PROTECT(allocVector(VECSXP, 3));	
SEXP query_index=PROTECT(allocVector(REALSXP, total_matches));
SEXP match_index=PROTECT(allocVector(REALSXP, total_matches));
SEXP stretch_index=PROTECT(allocVector(REALSXP, Nv+1));

SET_VECTOR_ELT(ans, 0, query_index);
SET_VECTOR_ELT(ans, 1, match_index);
SET_VECTOR_ELT(ans, 2, stretch_index);

double *qi=REAL(query_index);
double *mi=REAL(match_index);
double *si=REAL(stretch_index);

LIBMVL_OFFSET64 qi_idx=0, si_idx=1;
si[0]=1;
for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	LIBMVL_OFFSET64 key=hash[i] & key_mask;
	LIBMVL_OFFSET64 check=((hash[i])>>shm.key_bits) & check_mask;
	LIBMVL_OFFSET64 matches=0;
	
	for(LIBMVL_OFFSET64 j=shm.key_map[key]; j<shm.key_map[key+1];j++) {
		LIBMVL_OFFSET64 idx0=shm.indices[j];
		if(((idx0>>shm.index_bits) & check_mask)!=check)continue;
		LIBMVL_OFFSET64 idx1=idx0 & index_mask;
		qi[qi_idx]=i+1;
		mi[qi_idx]=idx1+1;
		qi_idx++;
		matches++;
		}
	if(matches<1) {
		qi[qi_idx]=i+1;
		mi[qi_idx]=NA_REAL;
		qi_idx++;
		}
	si[si_idx]=qi_idx+1;
	si_idx++;	
	}

if(qi_idx!=total_matches || si_idx!=Nv+1) {
	mvl_free_sorted_hash_map(&shm);
	free(hash);
	error("Internal error %lld vs %lld or %lld vs %lld\n", qi_idx, total_matches, si_idx, Nv+1);	
	}

mvl_free_sorted_hash_map(&shm);
free(hash);

SEXP names = PROTECT(Rf_allocVector(STRSXP, 3));
SET_STRING_ELT(names, 0, Rf_mkChar("index0"));
SET_STRING_ELT(names, 1, Rf_mkChar("index1"));
SET_STRING_ELT(names, 2, Rf_mkChar("stretches"));
Rf_setAttrib(ans, R_NamesSymbol, names);

UNPROTECT(5);
return(ans);
}

SEXP sorted_hash_map_index_scan(SEXP index0, SEXP fn, SEXP env)
{
LIBMVL_OFFSET64 index_offset, Nv, indices_free;
int index_idx, err;
SEXP ans, sa, R_fcall, tmp;
double *pd;
LIBMVL_SORTED_HASH_MAP shm;

decode_mvl_object(index0, &index_idx, &index_offset);

if(index_idx<0) {
	error("sorted hash map index is not an MVL OBJECT");
	return(R_NilValue);
	}

memset(&shm, 0, sizeof(shm));

if((err=mvl_load_sorted_hash_map_index(libraries[index_idx].ctx, MVL_CONTEXT_DATA(libraries[index_idx].ctx), MVL_CONTEXT_DATA_SIZE(libraries[index_idx].ctx), index_offset, &shm))!=0) {
	error("Error accessing sorted hash map index (%d): %s", err, mvl_strerror(libraries[index_idx].ctx));
	return(R_NilValue);
	}

if(!(shm.flags & MVL_INDEX_FLAG_POSITION_EXACT)) {
	mvl_free_sorted_hash_map(&shm);
	error("For now we only support scan of sorted hash map indices that are position exact");
	return(R_NilValue);
	}

Nv=shm.indices_free;

LIBMVL_OFFSET64 index_mask=((1LLU<<shm.index_bits)-1);

	
ans=PROTECT(allocVector(VECSXP, Nv));	

R_fcall = PROTECT(lang3(fn, R_NilValue, R_NilValue));

for(LIBMVL_OFFSET64 i=0;i<Nv;i++) {
	
	indices_free=1;
		
	if(indices_free<1)continue;
	
	sa=PROTECT(allocVector(REALSXP, indices_free));
	pd=REAL(sa);

	/*
	k=0;
	for(LIBMVL_OFFSET64 j=0;j<el.count;j++) {
		for(LIBMVL_OFFSET64 m=el.start[j]; m<el.stop[j];m++,k++)
			pd[k]=m+1;
		}
	*/
	pd[0]=(shm.indices[i] & index_mask)+1;

	SETCADR(R_fcall, ScalarReal(i+1));
	SETCADDR(R_fcall, sa);
//	fprintf(stderr, "%lld %d %d %d (a)\n", i, MAYBE_REFERENCED(sa), -1, -1);
	tmp=PROTECT(eval(R_fcall, env));
//	if(MAYBE_REFERENCED(tmp))tmp=duplicate(tmp);
//	fprintf(stderr, "%lld %d %d %d (b)\n", i, MAYBE_REFERENCED(sa), -1, MAYBE_REFERENCED(tmp));

	SET_VECTOR_ELT(ans, i, tmp);
	UNPROTECT(2);
	}
	
mvl_free_sorted_hash_map(&shm);
	
UNPROTECT(2);
return(ans);
}

static const R_CMethodDef cMethods[] = {
//    {"foo", (DL_FUNC) &foo, 4, foo_t},
//    {"bar_sym", (DL_FUNC) &bar, 0},
   {NULL, NULL, 0, NULL}
};

static const R_CallMethodDef callMethods[] = {
  {"mmap_library", (DL_FUNC) &mmap_library, 2},
  {"remap_library", (DL_FUNC) &remap_library, 2},
  {"close_library",  (DL_FUNC) &close_library, 1},
  {"compute_full_checksums",  (DL_FUNC) &compute_full_checksums, 1},
  {"verify_full_checksums",  (DL_FUNC) &verify_full_checksums, 1},
  {"verify_mvl_object_checksums",  (DL_FUNC) &verify_mvl_object_checksums, 1},
  {"find_directory_entries",  (DL_FUNC) &find_directory_entries, 2},
  {"get_directory",  (DL_FUNC) &get_directory, 1},
  {"read_metadata",  (DL_FUNC) &read_metadata, 2},
  {"read_lengths",  (DL_FUNC) &read_lengths, 2},
  {"read_storage_size",  (DL_FUNC) &read_storage_size, 2},
  {"compute_vector_stats",  (DL_FUNC) &compute_vector_stats, 2},
  {"read_types",  (DL_FUNC) &read_types, 2},
  {"get_vector_data_ptr",  (DL_FUNC) &get_vector_data_ptr, 2},
  {"read_vectors_raw",  (DL_FUNC) &read_vectors_raw, 2},
  {"read_vectors_idx_raw2",  (DL_FUNC) &read_vectors_idx_raw2, 3},
  {"read_vectors",  (DL_FUNC) &read_vectors, 2},
  {"read_vectors_idx3",  (DL_FUNC) &read_vectors_idx3, 3},
  {"read_vectors_int64",  (DL_FUNC) &read_vectors_int64, 2},
  {"read_vectors_idx3_int64",  (DL_FUNC) &read_vectors_idx3_int64, 3},
  {"add_directory_entries",  (DL_FUNC) &add_directory_entries, 3},
  {"mvl_is_enum_vector_optimal", (DL_FUNC) &mvl_is_enum_vector_optimal, 1},
  {"write_vector",  (DL_FUNC) &write_vector, 4},
  {"start_write_vector",  (DL_FUNC) &start_write_vector, 5},
  {"rewrite_vector",  (DL_FUNC) &rewrite_vector, 3},
  {"fused_write_vector",  (DL_FUNC) &fused_write_vector, 4},
  {"order_vectors",  (DL_FUNC) &order_vectors, 3},
  {"hash_vectors",  (DL_FUNC) &hash_vectors, 2},
  {"write_hash_vectors",  (DL_FUNC) &write_hash_vectors, 2},
  {"find_matches",  (DL_FUNC) &find_matches, 4},
  {"indexed_copy_vector",  (DL_FUNC) &indexed_copy_vector, 4},
  {"mvl_xlength_int",  (DL_FUNC) &mvl_xlength_int, 1},
  {"group_vectors",  (DL_FUNC) &group_vectors, 2},
  {"group_lapply",  (DL_FUNC) &group_lapply, 4},
  {"write_groups",  (DL_FUNC) &write_groups, 2},
  {"get_groups",  (DL_FUNC) &get_groups, 2},
  {"write_spatial_groups",  (DL_FUNC) &write_spatial_groups, 3},
  {"get_neighbors",  (DL_FUNC) &get_neighbors, 2},
  {"neighbors_lapply",  (DL_FUNC) &neighbors_lapply, 4},
  {"neighbors_matches",  (DL_FUNC) &neighbors_matches, 2},
  {"write_extent_index",  (DL_FUNC) &write_extent_index, 2},
  {"compute_repeats",  (DL_FUNC) &compute_repeats, 1},
  {"extent_index_lapply",  (DL_FUNC) &extent_index_lapply, 4},
  {"extent_index_matches",  (DL_FUNC) &extent_index_matches, 2},
  {"extent_index_scan",  (DL_FUNC) &extent_index_scan, 3},
  {"write_sorted_hash_map_index",  (DL_FUNC) &write_sorted_hash_map_index, 3},
  {"sorted_hash_map_index_lapply",  (DL_FUNC) &sorted_hash_map_index_lapply, 4},
  {"sorted_hash_map_index_scan",  (DL_FUNC) &sorted_hash_map_index_scan, 3},
  {"sorted_hash_map_index_matches",  (DL_FUNC) &sorted_hash_map_index_matches, 2},
  {"get_status",  (DL_FUNC) &get_status, 0},
   {NULL, NULL, 0}
};



void R_init_RMVL(DllInfo *info) {
  if(sizeof(LIBMVL_OFFSET64)!=8)error("Compilation error: LIBMVL_OFFSET64 is not 8-bytes long.");

  R_registerRoutines(info, cMethods, callMethods, NULL, NULL);
  R_useDynamicSymbols(info, FALSE);
  R_forceSymbols(info, TRUE);
}
