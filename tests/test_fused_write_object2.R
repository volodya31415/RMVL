require("RMVL")

# The full functionality of 64-bit "integer64" objects is enabled by loading packaget "bit64"
# Here we just testing loading and saving, which does not require "bit64" package

M1<-mvl_open("test1.mvl", append=TRUE, create=TRUE)

I0<-seq(10, 10.5, by=0.1)
mvl_write_object(M1, I0, "I0")

I1<-seq(0, 1, by=0.05)
class(I1)<-"integer64"

I2<-seq(2, 2.25, by=0.05)
class(I2)<-"integer64"

L1<-list(I1, I2)
mvl_fused_write_objects(M1, L1, "L1")

mvl_close(M1)

M2<-mvl_open("test1.mvl")

if(any(I0!=M2$I0)) {
	cat("I0 error 1\n")
	print(I0)
	cat("-----------\n")
	print(M2$I0)
	}

if(any(do.call(c, L1)!=M2$L1))cat("L1 error 1\n")

M1<-mvl_open("test1b.mvl", append=TRUE, create=TRUE)

flatten<-function(L) {
	return(lapply(L, function(x) { 
		if(!inherits(x, "MVL_OBJECT"))return(x)
		if(mvl_inherits(x, "data.frame"))return(x[,])
		return(x[])
		}))
	}

I3<-seq(3, 3.5, by=0.05)
class(I3)<-"integer64"

L1<-list(I3, M2["L1", ref=TRUE])
mvl_fused_write_objects(M1, L1, "L1")

L2<-list(M2["L1", ref=TRUE], I3)
mvl_fused_write_objects(M1, L2, "L2")

L3<-list(M2["L1", ref=TRUE], M2["L1", ref=TRUE])
mvl_fused_write_objects(M1, L3, "L3")

L4<-list(M2["L1", ref=TRUE], I3, M2["L1"], M2["L1", ref=TRUE][3:11])
mvl_fused_write_objects(M1, L4, "L4")

L5<-list(I3, M2["L1", ref=TRUE], M2["L1"][2:10])
mvl_fused_write_objects(M1, L5, "L5")

mvl_write_object(M1, M2["L1", ref=TRUE], "L1copy")

mvl_close(M1)

M1<-mvl_open("test1b.mvl")


if(any(do.call(c, flatten(L1))!=M1$L1)) {
	cat("L1 error 2\n")
	print(do.call(c, flatten(L1)))
	cat("-----------\n")
	print(M1$L1)
	}

if(any(do.call(c, flatten(L2))!=M1$L2)) {
	cat("L2 error 2\n")
	print(do.call(c, flatten(L2)))
	cat("-----------\n")
	print(M1$L2)
	}

if(any(do.call(c, flatten(L3))!=M1$L3)) {
	cat("L3 error 2\n")
	print(do.call(c, flatten(L3)))
	cat("-----------\n")
	print(M1$L2)
	}

if(any(do.call(c, flatten(L4))!=M1$L4)) {
	cat("L4 error 2\n")
	print(lapply(L4, class))
	print(unclass(M2["L1", ref=TRUE]))
	print(do.call(c, flatten(L4)))
	cat("-----------\n")
	print(M1$L4)
	}

if(any(do.call(c, flatten(L5))!=M1$L5)) {
	cat("L5 error 2\n")
	print(do.call(c, flatten(L5)))
	cat("-----------\n")
	print(M1$L5)
	}

if(any(mvl2R(M2$L1)!=mvl2R(M1$L1copy))) {
	cat("L1copy error 2\n")
	print(mvl2R(M2$L1))
	cat("-----------\n")
	print(mvl2R(M1$L1copy))
	}

mvl_close(M1)
mvl_close(M2)

unlink("test1.mvl")
unlink("test1b.mvl")




