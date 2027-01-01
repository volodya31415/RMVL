
#include "R_ext/Arith.h"
#define READ_VECTORS_NAME2(a, b) a##b
#define READ_VECTORS_NAME3(a, b) READ_VECTORS_NAME2(a,b)

#ifndef RV_SUFFIX
#define READ_VECTORS_NAME(a) a
#else
#define READ_VECTORS_NAME(a) READ_VECTORS_NAME3(a, RV_SUFFIX)
#endif

/* Returns v with one PROTECT held. */
static SEXP READ_VECTORS_NAME(read_enum_string_as_factor)(LIBMVL_CONTEXT *ctx,
                                                 LIBMVL_VECTOR *vec,
                                                 LIBMVL_OFFSET64 offset)
{
const unsigned char *data=MVL_CONTEXT_DATA(ctx);
LIBMVL_OFFSET64 data_size=MVL_CONTEXT_DATA_SIZE(ctx);
LIBMVL_OFFSET64 n=mvl_vector_length(vec);
LIBMVL_OFFSET64 levels_offset, nlevels, k;
LIBMVL_VECTOR *levels;
SEXP v, level_values, class;
int err, *out;

if(data==NULL || data_size<sizeof(LIBMVL_VECTOR_HEADER))
	error("Invalid MVL enum data");

if((err=mvl_validate_vector2(ctx, offset))!=0)
	error("Invalid enum vector");

levels_offset=mvl_vector_enum_levels(vec);
if(levels_offset==0)
	error("Enum has no levels vector");

if((err=mvl_validate_vector_type(levels_offset,
                                 LIBMVL_PACKED_LIST64,
                                 data, data_size))!=0)
	error("Invalid enum levels vector");

levels=(LIBMVL_VECTOR *)(data+levels_offset);
nlevels=mvl_vector_nentries(levels);

/* R factor codes are signed integers. */
if(n>(LIBMVL_OFFSET64)R_XLEN_T_MAX ||
   nlevels>(LIBMVL_OFFSET64)INT_MAX)
	error("Enum is too large for an R factor");

v=PROTECT(allocVector(INTSXP, (R_xlen_t)n));
level_values=PROTECT(allocVector(STRSXP, (R_xlen_t)nlevels));
out=INTEGER(v);

/* Construct the sorted levels attribute. */
for(k=0;k<nlevels;k++) {
	LIBMVL_OFFSET64 len;

	if(mvl_packed_list_validate_entry(levels, data, data_size, k)!=0)
		error("Invalid enum level");

	/* Code 0 is reserved for NA; NA is not a factor level. */
	if(mvl_packed_list_is_na(levels, data, k))
		error("NA is not a valid enum level");

	len=mvl_packed_list_get_entry_bytelength(levels, k);
	if(len>(LIBMVL_OFFSET64)INT_MAX)
		error("Enum level is too long for R");

	SET_STRING_ELT(level_values, (R_xlen_t)k,
		mkCharLenU(mvl_packed_list_get_entry(levels, data, k),
		           (int)len));
	}

/* Convert inline codes to R factor codes. */
for(k=0;k<n;k++) {
	LIBMVL_OFFSET64 code;

	if(mvl_vector_type(vec)==LIBMVL_VECTOR_ENUM_STRING_UINT8)
		code=mvl_vector_data_uint8(vec)[k];
	else if(mvl_vector_type(vec)==LIBMVL_VECTOR_ENUM_STRING_UINT16)
		code=mvl_vector_data_uint16(vec)[k];
	else
		code=mvl_vector_data_uint32(vec)[k];

	if(code==0) {
		out[k]=NA_INTEGER;
		}
	else {
		if(code>nlevels) {
			error("Enum code is outside the levels vector");
			out[k]=NA_INTEGER;
			} else
			out[k]=(int)code; /* codes are 1-based */
		}
	}

setAttrib(v, R_LevelsSymbol, level_values);

class=PROTECT(allocVector(STRSXP, 1));
SET_STRING_ELT(class, 0, mkChar("factor"));
classgets(v, class);

/* Leave v protected; release level_values and class. */
UNPROTECT(2);
return(v);
}

/* Returns v with one PROTECT held. */
static SEXP READ_VECTORS_NAME(read_enum_string_as_character)(LIBMVL_CONTEXT *ctx,
                                                 LIBMVL_VECTOR *vec,
                                                 LIBMVL_OFFSET64 offset)
{
const unsigned char *data=MVL_CONTEXT_DATA(ctx);
LIBMVL_OFFSET64 data_size=MVL_CONTEXT_DATA_SIZE(ctx);
LIBMVL_OFFSET64 n=mvl_vector_length(vec);
LIBMVL_OFFSET64 levels_offset, nlevels, k;
LIBMVL_VECTOR *levels;
SEXP v;
int err;

if(data==NULL || data_size<sizeof(LIBMVL_VECTOR_HEADER))
	error("Invalid MVL enum data");

if((err=mvl_validate_vector2(ctx, offset))!=0)
	error("Invalid enum vector");

levels_offset=mvl_vector_enum_levels(vec);
if(levels_offset==0)
	error("Enum has no levels vector");

if((err=mvl_validate_vector_type(levels_offset,
                                 LIBMVL_PACKED_LIST64,
                                 data, data_size))!=0)
	error("Invalid enum levels vector");

levels=(LIBMVL_VECTOR *)(data+levels_offset);
nlevels=mvl_vector_nentries(levels);

if(n>(LIBMVL_OFFSET64)R_XLEN_T_MAX)
	error("Enum is too long for R");

v=PROTECT(allocVector(STRSXP, (R_xlen_t)n));

for(k=0;k<n;k++) {
	LIBMVL_OFFSET64 code, level_idx, len;

	if(mvl_vector_type(vec)==LIBMVL_VECTOR_ENUM_STRING_UINT8)
		code=mvl_vector_data_uint8(vec)[k];
	else if(mvl_vector_type(vec)==LIBMVL_VECTOR_ENUM_STRING_UINT16)
		code=mvl_vector_data_uint16(vec)[k];
	else
		code=mvl_vector_data_uint32(vec)[k];

	if(code==0) {
		SET_STRING_ELT(v, (R_xlen_t)k, NA_STRING);
		continue;
		}

	if(code>nlevels) {
		error("Enum code %llu is outside the %llu levels vector", code, nlevels);
		SET_STRING_ELT(v, (R_xlen_t)k, NA_STRING);
		continue;
		}		

	level_idx=code-1;

	if(mvl_packed_list_validate_entry(levels, data, data_size,
	                                  level_idx)!=0)
		error("Invalid enum level");

	/* Match packed-list NA handling. */
	if(mvl_packed_list_is_na(levels, data, level_idx)) {
		SET_STRING_ELT(v, (R_xlen_t)k, NA_STRING);
		continue;
		}

	len=mvl_packed_list_get_entry_bytelength(levels, level_idx);
	if(len>(LIBMVL_OFFSET64)INT_MAX)
		error("Enum level is too long for R");

	SET_STRING_ELT(v, (R_xlen_t)k,
		mkCharLenU(mvl_packed_list_get_entry(levels, data, level_idx),
		           (int)len));
	}

return(v);
}

SEXP READ_VECTORS_NAME(read_vectors)(SEXP idx0, SEXP offsets)
{
int idx;
SEXP ans, v, class;
long i, j;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
double *doffset2=(double *)&offset;
LIBMVL_VECTOR *vec;

double *pd;
int *pi;
unsigned char *pc;

if(length(idx0)!=1) {
	error("read_vectors first argument must be a single integer");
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
			v=PROTECT(allocVector(RAWSXP, mvl_vector_length(vec)));
			pc=RAW(v);
			for(j=0;j<mvl_vector_length(vec);j++)
				pc[j]=mvl_vector_data_uint8(vec)[j];
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			//SET_VECTOR_ELT(ans, i, mkCharLenU(mvl_vector_data_uint8(v), mvl_vector_length(vec)));
			break;
		case LIBMVL_VECTOR_CSTRING:
			v=PROTECT(allocVector(STRSXP, 1));
			LIBMVL_OFFSET64 len=mvl_vector_length(vec);
			if(len>(1L<<30)) {
				warning("CSTRING is too long, truncated to 1<<30");
				len=1L<<30;
				}
			if(mvl_string_is_na((char *)mvl_vector_data_uint8(vec), len))
				SET_STRING_ELT(v, 0, NA_STRING);
				else
				SET_STRING_ELT(v, 0, mkCharLenU(mvl_vector_data_uint8(vec), len));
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
		case LIBMVL_VECTOR_INT64:
#ifdef RV_INTEGER64
			v=PROTECT(allocVector(REALSXP, mvl_vector_length(vec)));
			pd=REAL(v);
			long long *pi64=(long long *)pd;
			for(j=0;j<mvl_vector_length(vec);j++)
				pi64[j]=mvl_vector_data_int64(vec)[j];
			class=PROTECT(allocVector(STRSXP, 1));
			SET_STRING_ELT(class, 0, mkChar("integer64"));
			classgets(v, class);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(2);
			break;
#else
			warning("Converted 64-bit integers to doubles");
			v=PROTECT(allocVector(REALSXP, mvl_vector_length(vec)));
			pd=REAL(v);
			for(j=0;j<mvl_vector_length(vec);j++)
				pd[j]=mvl_vector_data_int64(vec)[j];
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
#endif
		case LIBMVL_VECTOR_FLOAT:
			//warning("Converted 32-bit floats to doubles");
			v=PROTECT(allocVector(REALSXP, mvl_vector_length(vec)));
			pd=REAL(v);
			for(j=0;j<mvl_vector_length(vec);j++)
				pd[j]=mvl_vector_data_float(vec)[j];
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
			for(j=0;j<mvl_vector_length(vec)-1;j++) {
				if(mvl_packed_list_is_na(vec, MVL_CONTEXT_DATA(libraries[idx].ctx), j))
					SET_STRING_ELT(v, j, NA_STRING);
					else {
					LIBMVL_OFFSET64 len= mvl_packed_list_get_entry_bytelength(vec, j);
					if(len>(1L<<30)) {
						warning("String in LIBMVL_PACKED_LIST64 is too long, truncated to 1<<30");
						len=1L<<30;
						}
					SET_STRING_ELT(v, j, mkCharLenU(mvl_packed_list_get_entry(vec, MVL_CONTEXT_DATA(libraries[idx].ctx), j), len));
					}
				}
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
		case LIBMVL_VECTOR_ENUM_STRING_UINT32:
			v=READ_VECTORS_NAME(read_enum_string_as_character)(libraries[idx].ctx, vec, offset);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		default:
			warning("Unknown vector type");
			SET_VECTOR_ELT(ans, i, R_NilValue);
			break;
		}
	}

UNPROTECT(1);
return(ans);
}

static void READ_VECTORS_NAME(read_enum_string_at)(LIBMVL_CONTEXT *ctx,
                                                   LIBMVL_VECTOR *vec,
                                                   LIBMVL_VECTOR *levels,
                                                   LIBMVL_OFFSET64 nlevels,
                                                   LIBMVL_OFFSET64 source_idx,
                                                   SEXP out,
                                                   R_xlen_t out_idx)
{
const unsigned char *data=MVL_CONTEXT_DATA(ctx);
LIBMVL_OFFSET64 data_size=MVL_CONTEXT_DATA_SIZE(ctx);
LIBMVL_OFFSET64 code, level_idx, len;

if(data==NULL)
	error("Invalid MVL enum data");

if(source_idx>=mvl_vector_length(vec))
	error("Enum source index is out of range");

if(mvl_vector_type(vec)==LIBMVL_VECTOR_ENUM_STRING_UINT8)
	code=mvl_vector_data_uint8(vec)[source_idx];
else if(mvl_vector_type(vec)==LIBMVL_VECTOR_ENUM_STRING_UINT16)
	code=mvl_vector_data_uint16(vec)[source_idx];
else if(mvl_vector_type(vec)==LIBMVL_VECTOR_ENUM_STRING_UINT32)
	code=mvl_vector_data_uint32(vec)[source_idx];
else {
	error("Invalid enum vector type");
	return;
	}

if(code==0) {
	SET_STRING_ELT(out, out_idx, NA_STRING);
	return;
	}

if(code>nlevels) {
	SET_STRING_ELT(out, out_idx, NA_STRING);
	warning("Enum code %llu is outside the levels vector (nlevels=%llu)", code, nlevels);
	return;
	}

level_idx=code-1;

if(mvl_packed_list_validate_entry(levels, data, data_size,
                                  level_idx)!=0) {
                                  SET_STRING_ELT(out, out_idx, NA_STRING);
                                  warning("Invalid enum level entry");
                                  }

if(mvl_packed_list_is_na(levels, data, level_idx)) {
	SET_STRING_ELT(out, out_idx, NA_STRING);
	return;
	}

len=mvl_packed_list_get_entry_bytelength(levels, level_idx);
if(len>(LIBMVL_OFFSET64)INT_MAX) {
	warning("Enum level is too long for R, truncating");
	len=INT_MAX-1;
	}

SET_STRING_ELT(out, out_idx,
	mkCharLenU(mvl_packed_list_get_entry(levels, data, level_idx),
	           (int)len));
}

/* This function accepts vectors in variety of formats */
SEXP READ_VECTORS_NAME(read_vectors_idx3)(SEXP idx0, SEXP offsets, SEXP indicies)
{
int idx;
SEXP ans, v, class;
long i;
double doffset;
LIBMVL_OFFSET64 *offset0=(LIBMVL_OFFSET64 *)&doffset;
LIBMVL_OFFSET64 offset;
LIBMVL_VECTOR *vec, *vec_idx=NULL;
LIBMVL_OFFSET64 N, N0;

double * restrict pd;
int * restrict pi;
unsigned char * restrict pc;
LIBMVL_OFFSET64 * restrict poffs;
double * restrict pd2;

if(length(idx0)!=1) {
	error("read_vectors_idx3 first argument must be a single integer");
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
	
if(TYPEOF(indicies)==VECSXP) {
	int data_idx;
	LIBMVL_OFFSET64 data_offset;
	decode_mvl_object(indicies, &data_idx, &data_offset);
	vec_idx=get_mvl_vector(data_idx, data_offset);
		
	if(vec_idx==NULL) {
		error("Invalid MVL object or R vector passed as indices");
		return(R_NilValue);
		}
	}
	

ans=PROTECT(allocVector(VECSXP, xlength(offsets)));
for(i=0;i<xlength(offsets);i++) {
	doffset=REAL(offsets)[i];
	offset=*offset0;
	int err;
	if((err=mvl_validate_vector2(libraries[idx].ctx, offset))) {
		error("Invalid MVL vector offset");
		SET_VECTOR_ELT(ans, i, R_NilValue);
		continue;
		}
	vec=(LIBMVL_VECTOR *)(&MVL_CONTEXT_DATA(libraries[idx].ctx)[offset]);


	N0=mvl_vector_length(vec);
	
		
	switch(TYPEOF(indicies)) { 
		case VECSXP: {
			
			switch(mvl_vector_type(vec_idx)) {
				case LIBMVL_VECTOR_OFFSET64:
				case LIBMVL_VECTOR_INT32:
				case LIBMVL_VECTOR_INT64:
				case LIBMVL_VECTOR_DOUBLE:
				case LIBMVL_VECTOR_FLOAT:
					N=mvl_vector_length(vec_idx);
					break;
				default:
					error("Cannot interpret MVL object as indices");
					UNPROTECT(1);
					return(R_NilValue);
					break;
				}
			
			break;
			}
		case REALSXP:
		case INTSXP: {
			N=xlength(indicies);
			break; 
			} 
		case LGLSXP: {
			N=0;
			int *pi=LOGICAL(indicies);
			for(LIBMVL_OFFSET64 j=0;j<xlength(indicies);j++)
				if(pi[j] && (pi[j]!=NA_LOGICAL))N++;
			break; 
			}
		case NILSXP: { 
			N=N0;
			break; 
			} 
		default:
			N=0;
			error("Cannot handle R index type %d", TYPEOF(indicies));
			UNPROTECT(1);
			return(R_NilValue);
			break; 
		}
		
#define INDEX_LOOP(line, line_default) \
	{ \
	switch(TYPEOF(indicies)) { \
		case VECSXP: { \
			switch(mvl_vector_type(vec_idx)) { \
				case LIBMVL_VECTOR_OFFSET64: \
					for(LIBMVL_OFFSET64 j=0;j<N;j++) { \
						LIBMVL_OFFSET64 j0=indexR2c(mvl_vector_data_int64(vec_idx)[j], N0); \
						if(j0<N0) { \
							line ;\
							} else { \
							line_default ;\
							} \
						} \
					break; \
				case LIBMVL_VECTOR_INT32: \
					for(LIBMVL_OFFSET64 j=0;j<N;j++) { \
						LIBMVL_OFFSET64 j0=indexR2c(mvl_vector_data_int32(vec_idx)[j], N0); \
						if(j0<N0) { \
							line ;\
							} else { \
							line_default ;\
							} \
						} \
					break; \
				case LIBMVL_VECTOR_INT64: \
					for(LIBMVL_OFFSET64 j=0;j<N;j++) { \
						LIBMVL_OFFSET64 j0=indexR2c(mvl_vector_data_int64(vec_idx)[j], N0); \
						if(j0<N0) { \
							line ;\
							} else { \
							line_default ;\
							} \
						} \
					break; \
				case LIBMVL_VECTOR_DOUBLE: \
					for(LIBMVL_OFFSET64 j=0;j<N;j++) { \
						double vpidx=mvl_vector_data_double(vec_idx)[j]; \
						LIBMVL_OFFSET64 j0=isfinite(vpidx) ? indexR2c(vpidx, N0) : N0; \
						if(j0<N0) { \
							line ;\
							} else { \
							line_default ;\
							} \
						} \
					break; \
				case LIBMVL_VECTOR_FLOAT: \
					for(LIBMVL_OFFSET64 j=0;j<N;j++) { \
						LIBMVL_OFFSET64 j0=indexR2c(mvl_vector_data_float(vec_idx)[j], N0); \
						if(j0<N0) { \
							line ;\
							} else { \
							line_default ;\
							} \
						} \
					break; \
				default: \
					break; \
				} \
			break; \
			} \
		case REALSXP: {\
			double * restrict pidx=REAL(indicies); \
			for(LIBMVL_OFFSET64 j=0;j<N;j++) { \
				double vpidx=pidx[j]; \
				LIBMVL_OFFSET64 j0=isfinite(vpidx) ? indexR2c(vpidx, N0) : N0; \
				if(j0<N0) { \
					line ;\
					} else { \
					line_default ;\
					} \
				} \
			break; \
			} \
		case INTSXP: { \
			int * restrict pidx=INTEGER(indicies); \
			for(LIBMVL_OFFSET64 j=0;j<N;j++) { \
				LIBMVL_OFFSET64 j0=indexR2c(pidx[j], N0); \
				if(j0<N0) { \
					line ;\
					} else { \
					line_default ;\
					} \
				} \
			break; \
			} \
		case LGLSXP: { \
			int * restrict pidx=LOGICAL(indicies); \
			for(LIBMVL_OFFSET64 j0=0,j=0;j0<xlength(indicies);j0++) \
				if(pidx[j0] && (pidx[j0]!=NA_LOGICAL)) { \
					line; \
					j++; \
					} else { \
					line_default ;\
					} \
			break; \
			} \
		case NILSXP: { \
			for(LIBMVL_OFFSET64 j=0;j<N;j++) { \
				LIBMVL_OFFSET64 j0=j; \
					{ \
					line ;\
					} \
				} \
			break; \
			} \
		default:\
			break; \
		} \
	}

	
	switch(mvl_vector_type(vec)) {
		case LIBMVL_VECTOR_UINT8:
			v=PROTECT(allocVector(RAWSXP, N));
			pc=RAW(v);
			INDEX_LOOP(pc[j]=mvl_vector_data_uint8(vec)[j0], pc[j]=0);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			//SET_VECTOR_ELT(ans, i, mkCharLenU(mvl_vector_data_uint8(v), mvl_vector_length(vec)));
			break;
		case LIBMVL_VECTOR_CSTRING:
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
			INDEX_LOOP(pi[j]=mvl_vector_data_int32(vec)[j0], pi[j]=NA_INTEGER);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_INT64:
#ifdef RV_INTEGER64
			v=PROTECT(allocVector(REALSXP, N));
			pd=REAL(v);
			long long *pi64=(long long *)pd;
			INDEX_LOOP(pi64[j]=mvl_vector_data_int64(vec)[j0], pi64[j]=RMVL_NA_integer64);
			Rf_classgets(v, PROTECT(Rf_mkString("integer64")));
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(2);
			break;
#else
			warning("Converted 64-bit integers to doubles");
			v=PROTECT(allocVector(REALSXP, N));
			pd=REAL(v);
			INDEX_LOOP(pd[j]=mvl_vector_data_int64(vec)[j0], pd[j]=NA_REAL);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
#endif
		case LIBMVL_VECTOR_FLOAT:
			//warning("Converted 32-bit floats to doubles");
			v=PROTECT(allocVector(REALSXP, N));
			pd=REAL(v);
			INDEX_LOOP(pd[j]=mvl_vector_data_float(vec)[j0], pd[j]=NA_REAL);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_DOUBLE:
			v=PROTECT(allocVector(REALSXP, N));
			pd=REAL(v);
			pd2=mvl_vector_data_double(vec);
			INDEX_LOOP(pd[j]=pd2[j0], pd[j]=NA_REAL);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_OFFSET64:
			v=PROTECT(allocVector(REALSXP, N));
			poffs=(LIBMVL_OFFSET64 *)REAL(v);
			INDEX_LOOP(poffs[j]=mvl_vector_data_offset(vec)[j0], poffs[j]=0);
			class=PROTECT(allocVector(STRSXP, 1));
			SET_STRING_ELT(class, 0, mkChar("MVL_OFFSET"));
			classgets(v, class);
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(2);
			break;
		case LIBMVL_PACKED_LIST64:
			v=PROTECT(allocVector(STRSXP, N));
			/* TODO: check that vector length is within R limits */
			INDEX_LOOP( {
				void *data=MVL_CONTEXT_DATA(libraries[idx].ctx);
				if(mvl_packed_list_is_na(vec, data, j0))
					SET_STRING_ELT(v, j, NA_STRING);
					else {
					LIBMVL_OFFSET64 len=mvl_packed_list_get_entry_bytelength(vec, j0);
					if(len>(1L<<30)) {
						len=1L<<30;
						warning("String longer than 1<<30, truncating");
						}
					SET_STRING_ELT(v, j, mkCharLenU(mvl_packed_list_get_entry(vec, data, j0), len));
					}
				}, SET_STRING_ELT(v, j, NA_STRING));
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
		case LIBMVL_VECTOR_ENUM_STRING_UINT8:
		case LIBMVL_VECTOR_ENUM_STRING_UINT16:
		case LIBMVL_VECTOR_ENUM_STRING_UINT32: {
			unsigned char *data=MVL_CONTEXT_DATA(libraries[idx].ctx);
			LIBMVL_OFFSET64 data_size=MVL_CONTEXT_DATA_SIZE(libraries[idx].ctx);
			LIBMVL_OFFSET64 levels_offset, nlevels;
			LIBMVL_VECTOR *levels;
			int err;
		
			if(data==NULL || data_size<sizeof(LIBMVL_VECTOR_HEADER))
				error("Invalid MVL enum data");
		
			if(N>(LIBMVL_OFFSET64)R_XLEN_T_MAX)
				error("Enum result is too long for R");
		
			levels_offset=mvl_vector_enum_levels(vec);
			if(levels_offset==0)
				error("Enum has no levels vector");
		
			if((err=mvl_validate_vector_type(levels_offset,
			                                 LIBMVL_PACKED_LIST64,
			                                 data, data_size))!=0)
				error("Invalid enum levels vector");
		
			levels=(LIBMVL_VECTOR *)(data+levels_offset);
			nlevels=mvl_vector_nentries(levels);
		
			v=PROTECT(allocVector(STRSXP, (R_xlen_t)N));
		
			INDEX_LOOP(
				READ_VECTORS_NAME(read_enum_string_at)(
					libraries[idx].ctx, vec, levels, nlevels,
					j0, v, (R_xlen_t)j),
				SET_STRING_ELT(v, (R_xlen_t)j, NA_STRING)
			);
		
			SET_VECTOR_ELT(ans, i, v);
			UNPROTECT(1);
			break;
			}
		default:
			warning("Unknown vector type");
			SET_VECTOR_ELT(ans, i, R_NilValue);
			break;
		}
	}
#undef INDEX_LOOP
	
UNPROTECT(1);
return(ans);
}

#undef READ_VECTORS_NAME
#undef READ_VECTORS_NAME2
#undef READ_VECTORS_NAME3
