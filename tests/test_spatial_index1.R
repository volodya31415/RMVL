require("RMVL")

M<-mvl_open("test1.mvl", append=TRUE, create=TRUE)

df_data<-data.frame(x=sin(1:100), y=1:100)

mvl_write_object(M, df_data, "df1")

M<-mvl_remap(M)

Nbits<-5

mvl_write_spatial_index1(M, list(M$df1[,"x",ref=TRUE], M$df1[,"y", ref=TRUE]),
								c(Nbits, Nbits), "df1_spatial_index")

M<-mvl_remap(M)

df_query<-data.frame(x2=c(0.5, 0.6, -0.8, sin(30), sin(40)), y2=c(2, 3.5, 50, 30, 40))

L1<-mvl_get_neighbors(M["df1_spatial_index"], df_query)

L2<-mvl_index_lapply(M["df1_spatial_index"], df_query,
					function(i, idx) { return(list(i, idx))})

L3<-mvl_index_lapply(M["df1_spatial_index"], df_query)

df_L3<-cbind(df_query[L3$index0,], df_data[L3$index1,])
df_L3[,"delta_x"]<-df_L3[,"x2"]-df_L3[,"x"]
df_L3[,"delta_y"]<-df_L3[,"y2"]-df_L3[,"y"]
df_L3[,"x_valid"]<-is.na(L3$index1) | (abs(df_L3[,"delta_x"])*2^Nbits<=2)
df_L3[,"y_valid"]<-is.na(L3$index1) | (abs(df_L3[,"delta_x"])*2^Nbits<=100)

if(length(L1)!=dim(df_query)[1]) {
	print(L1)
	print(L2)
	print(L3)
	print(df_L3)
	}

if(length(L2)!=dim(df_query)[1]) {
	print(L1)
	print(L2)
	print(L3)
	print(df_L3)
	}

if(length(L3$stretches)!=dim(df_query)[1]+1) {
	print(L1)
	print(L2)
	print(L3)
	print(df_L3)
	}

for(i in 1:(dim(df_query)[1])) {
	if(!isTRUE(all.equal(L1[[i]], L2[[i]][[2]]))) {
		print(L1)
		print(L2)
		print(L3)
		print(df_L3)
		stop("L1-L2 mismatch at ", i)
		}
	L1v<-L1[[i]]
	if(length(L1v)<1)L1v<-as.numeric(NA)
	if(!isTRUE(all.equal(L1v, L3$index1[seq.int(L3$stretches[i], L3$stretches[i+1]-1, 1)]))) {
		print(L1)
		print(L2)
		print(L3)
		print(df_L3)
		print(L1[[i]])
		print(L3$index1[seq.int(L3$stretches[i], L3$stretches[i+1]-1, 1)])
		stop("L1-L3 mismatch at ", i)
		}
	}

if(any(!df_L3[,"x_valid"]) || any(!df_L3[,"y_valid"])) {
	print(L1)
	print(L2)
	print(L3)
	print(df_L3)
	}

mvl_close(M)
unlink("test1.mvl")
