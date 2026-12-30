require("RMVL")

M<-mvl_open("test1.mvl", create=TRUE, append=TRUE)

u<-as.character((1:1.05e6) %% 15)
attr(u, "MVL_TYPE")<-10004
mvl_write_object(M, u, name="u")

v<-as.character((1:1.06e6) %% 1550)
attr(v, "MVL_TYPE")<-10004
mvl_write_object(M, v, name="v")

x<-as.character((1:1024) %% 3)
attr(x, "MVL_TYPE")<-10004
mvl_write_object(M, x, name="x")

y<-as.character((11:71024) %% 257)
attr(y, "MVL_TYPE")<-10004
mvl_write_object(M, y, name="y")

z<-as.character(1025:1500)
attr(z, "MVL_TYPE")<-10000
mvl_write_object(M, z, name="z") 

t<-as.character(2025:1.5e6)
attr(t, "MVL_TYPE")<-10000
mvl_write_object(M, t, name="t")

# length of u, v and t must be above REWRITE_BUF_SIZE

mvl_close(M)

M<-mvl_open("test1.mvl")

print(M["x", ref=TRUE])

print(M["y", ref=TRUE])

#print(mvl_object_stats(M["x", ref=TRUE]))

print(M["x"])

print(M["x", ref=TRUE][2:4])


print(mvl_hash_vectors(list(M["x", ref=TRUE]))[1:10])

print(mvl_order_vectors(list(M["y", ref=TRUE]), decreasing=TRUE)[1:10])

M2<-mvl_open("test2.mvl", append=TRUE, create=TRUE)

idx<-2:8

mvl_indexed_copy(M2, M["x", ref=TRUE], idx, name="x_idx")
mvl_indexed_copy(M2, M["y", ref=TRUE], idx, name="y_idx")

idx2<-2+(1:10000) %% 5

mvl_indexed_copy(M2, M["x", ref=TRUE], idx2, name="x_idx2")
mvl_indexed_copy(M2, M["y", ref=TRUE], idx2, name="y_idx2")

mvl_fused_write_objects(M2, list(M["x", ref=TRUE], M["y", ref=TRUE]), name="xy1")

mvl_fused_write_objects(M2, list(M["y", ref=TRUE], M["x", ref=TRUE]), name="yx1")

mvl_fused_write_objects(M2, list(M["x", ref=TRUE], M["y", ref=TRUE], M["z", ref=TRUE]), name="xyz1")

mvl_fused_write_objects(M2, list(M["z", ref=TRUE], M["y", ref=TRUE], M["x", ref=TRUE]), name="zyx1")

w<-as.character(1600:1660)
attr(w, "MVL_TYPE")<-10004

mvl_fused_write_objects(M2, list(w, M["x", ref=TRUE], M["y", ref=TRUE]), name="wxy1")

mvl_fused_write_objects(M2, list(M["x", ref=TRUE], M["y", ref=TRUE], w), name="xyw1")


mvl_fused_write_objects(M2, list(w, M["x", ref=TRUE], M["y", ref=TRUE], M["z", ref=TRUE]), name="wxyz1")

mvl_fused_write_objects(M2, list(M["x", ref=TRUE], M["y", ref=TRUE], M["z", ref=TRUE], w), name="xyzw1")

mvl_fused_write_objects(M2, list(M["u", ref=TRUE],  M["v", ref=TRUE], M["x", ref=TRUE], M["y", ref=TRUE], M["z", ref=TRUE], w), name="uvxyzw1")

mvl_fused_write_objects(M2, list(M["v", ref=TRUE],  M["u", ref=TRUE], M["x", ref=TRUE], M["y", ref=TRUE], M["z", ref=TRUE], w), name="vuxyzw1")

mvl_fused_write_objects(M2, list(M["t", ref=TRUE],  M["u", ref=TRUE],  M["v", ref=TRUE], M["x", ref=TRUE], M["y", ref=TRUE], M["z", ref=TRUE], w), name="tuvxyzw1")

mvl_fused_write_objects(M2, list(M["u", ref=TRUE],  M["v", ref=TRUE], M["x", ref=TRUE], M["y", ref=TRUE], M["z", ref=TRUE], w, M["t", ref=TRUE]), name="uvxyzwt1")

mvl_write_extent_index(M2, list(M["y", ref=TRUE]), "index_y1")

mvl_indexed_copy(M2, M["y", ref=TRUE], c(1:20), name="y_short1")

M2<-mvl_remap(M2)

print(M2["xy1", ref=TRUE])

print(M2$xy1[2:10])
print(M2$yx1[2:10])
print(M2$xyz1[2:10])
print(M2$zyx1)
print(M2$zyx1[2:10])
print(M2$wxyz1[2:10])
print(M2$xyzw1[2:10])

LL<-unlist(mvl_index_lapply(M2$index_y1, list(y[1:20]), function(i, j) { return(sum(M$y[j]!=y[i])) }))
if(any(LL>0))print(LL)

LL<-unlist(mvl_index_lapply(M2$index_y1, list(M2["y_short1", ref=TRUE]), function(i, j) { return(sum(M$y[j]!=y[i])) }))
if(any(LL>0))print(LL)


compare_vectors<-function(a0, b0, test_name="") {
	a<-mvl2R(a0)
	b<-mvl2R(b0)
#	if(length(a)!=length(b) || any(a!=b | is.na(a)!=is.na(b))) {
	if(!identical(a, b, single.NA=TRUE)) {
		cat("Error in", test_name, ":\n")
		cat("Lengths:", length(a), "vs", length(b), "\n")
		idx<-which(a!=b | is.na(a)!=is.na(b))
		cat("Found", length(idx), "different values\n")
		if(length(idx)>10)idx<-idx[1:10]
		print(idx)
		print(a[idx])
                print(b[idx])
		print(mvl_object_stats(b0))
		}
	}

compare_vectors(x[idx], M2["x_idx"], "x_idx")
compare_vectors(y[idx], M2["y_idx"], "y_idx")

compare_vectors(x[idx2], M2["x_idx2"], "x_idx2")
compare_vectors(y[idx2], M2["y_idx2"], "y_idx2")

compare_vectors(c(x,y), M2["xy1"], "xy1")
compare_vectors(c(y,x), M2["yx1"], "xy1")
compare_vectors(c(x,y,z), M2["xyz1"], "xyz1")
compare_vectors(c(z,y,x), M2["zyx1"], "zyx1")
compare_vectors(c(w,x,y), M2["wxy1"], "wxy1")
compare_vectors(c(x,y,w), M2["xyw1"], "xyw1")
compare_vectors(c(u,v,x,y,z,w), M2["uvxyzw1"], "uvxyzw1")
compare_vectors(c(w,x,y,z), M2["wxyz1"], "wxyz1")
compare_vectors(c(x,y,z,w), M2["xyzw1"], "xyzw1")
compare_vectors(c(u,v,x,y,z,w), M2["uvxyzw1"], "uvxyzw1")
compare_vectors(c(v,u,x,y,z,w), M2["vuxyzw1"], "vuxyzw1")
compare_vectors(c(t,u,v,x,y,z,w), M2["tuvxyzw1"], "tuvxyzw1")
compare_vectors(c(u,v,x,y,z,w,t), M2["uvxyzwt1"], "uvxyzwt1")

#compare_vectors(mvl_hash_vectors(list(x)), mvl_hash_vectors(list(M["x", ref=TRUE])), "hash_x")


mvl_close(M2)

unlink("test1.mvl")
unlink("test2.mvl")
