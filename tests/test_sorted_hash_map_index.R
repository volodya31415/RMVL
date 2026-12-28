require("RMVL")
 
M3<-mvl_open("test2.mvl", append=TRUE, create=TRUE)
L<-list()
df<-data.frame(x=as.integer((1:1e5) %% 11), y=round(cos(1:1e5)*1000), s=rep(c("a", "b"), 5e4))
mvl_write_object(M3, df, "test_object")

M3<-mvl_remap(M3)

mvl_write_sorted_hash_map_index(M3, list(M3$test_object[,"x", ref=TRUE]), "test_object_sorted_hash_map_index_x")
mvl_write_sorted_hash_map_index(M3, list(M3$test_object[,"y", ref=TRUE]), "test_object_sorted_hash_map_index_y")
mvl_write_sorted_hash_map_index(M3, list(M3$test_object[,"s", ref=TRUE]), "test_object_sorted_hash_map_index_s")

mvl_write_sorted_hash_map_index(M3, list(M3$test_object[,"y", ref=TRUE]), "test_object_sorted_hash_map_index_y_no_hash", do.hash=FALSE)

mvl_close(M3)

M3<-mvl_open("test2.mvl")
L2<-M3["test_object", ref=TRUE]

N<-dim(df)[1]

idx0<-c(5,7,50:100)

S1<-sum(df[df[,"x"] %in% idx0, "y"])
S2<-sum(unlist(mvl_index_lapply(M3["test_object_sorted_hash_map_index_x", ref=TRUE], list(as.integer(idx0)), function(i, idx) {
	return(sum(M3$test_object[idx, "y"]))
	})))
if(abs(S1-S2)>1e-5)cat("test1 failed: S1=", S1, "S2=", S2, "\n")

S2<-sum(unlist(mvl_index_lapply(M3["test_object_sorted_hash_map_index_x", ref=TRUE], list(as.numeric(idx0)), function(i, idx) {
	return(sum(M3$test_object[idx, "y"]))
	})))
if(abs(S1-S2)>1e-5)cat("test2 failed: S1=", S1, "S2=", S2, "\n")

S1<-sum(df[df[,"s"]=="a", "y"])
S2<-sum(unlist(mvl_index_lapply(M3["test_object_sorted_hash_map_index_s", ref=TRUE], list("a"), function(i, idx) {
	return(sum(M3$test_object[idx, "y"]))
	})))
if(abs(S1-S2)>1e-5)cat("test2s failed: S1=", S1, "S2=", S2, "\n")

compare_vectors<-function(a0, b0, test_name="") {
	a<-mvl2R(a0)
	b<-mvl2R(b0)
	if(length(a)!=length(b) || any(a!=b | is.na(a)!=is.na(b))) {
		cat("Error in", test_name, ":\n")
		cat("Lengths:", length(a), "vs", length(b), "\n")
		idx<-which(a!=b | is.na(a)!=is.na(b))
		cat("Found", length(idx), "different values\n")
		if(length(idx)>10)idx<-idx[1:10]
		print(idx)
		print(a[idx])
                print(b[idx])
		#print(mvl_object_stats(b0))
		}
	}

L<-mvl_index_lapply(M3["test_object_sorted_hash_map_index_y"], list(df[,"y"]))
compare_vectors(df[L[[1]],"y"], df[L[[2]], "y"], "test3 y")

L<-mvl_index_lapply(M3["test_object_sorted_hash_map_index_x"], list(df[2:30,"x"]))
compare_vectors(df[1+L[[1]],"x"], df[L[[2]], "x"], "test3 x")

L<-mvl_index_lapply(M3["test_object_sorted_hash_map_index_y_no_hash"], list(df[,"y"]))
compare_vectors(df[L[[1]],"y"], df[L[[2]], "y"], "test3 y")

mvl_close(M3)

unlink("test2.mvl")

