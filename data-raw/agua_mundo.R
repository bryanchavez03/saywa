# Rivers and lakes for the location maps: Natural Earth (public domain), 1:10 m in
# Latin America and 1:50 m elsewhere
suppressMessages(library(sf)); sf_use_s2(FALSE)
r<-function(f) st_read(paste0("/tmp/ne/",f,".geojson"),quiet=TRUE)
caja<-st_as_sfc(st_bbox(c(xmin=-93,ymin=-56,xmax=-32,ymax=24),crs=4326))
une<-function(a,b,tipo,tol){ n<-function(x) if("scalerank"%in%names(x)) x$scalerank else x$Scalerank
 f<-function(x,k) st_sf(tipo=tipo,rango=as.integer(n(x)),nombre=as.character(x$name),geometry=st_geometry(x))
 a<-f(a);b<-f(b); a<-a[lengths(st_intersects(a,caja))>0,]; b<-b[lengths(st_intersects(b,caja))==0,]
 rbind(st_simplify(a,dTolerance=tol),b)}
x<-rbind(une(r("ne_10m_rivers_lake_centerlines"),r("ne_50m_rivers_lake_centerlines"),"rio",0.004),une(r("ne_10m_lakes"),r("ne_50m_lakes"),"lago",0.004))
x<-x[!st_is_empty(x),]; x<-st_set_precision(x,1e4); x<-st_as_sf(st_as_sfc(st_as_binary(st_geometry(x),precision=1e4),crs=4326)) |> cbind(st_drop_geometry(x))
st_geometry(x)<-"geometry"; k<-which(!st_is_valid(x)); if(length(k)) st_geometry(x)[k]<-st_make_valid(st_geometry(x)[k]); print(table(x$tipo));
p<-x[lengths(st_intersects(x,st_as_sfc(st_bbox(c(xmin=-81.5,ymin=-18.5,xmax=-68.5,ymax=0),crs=4326))))>0,]; print(unique(p$nombre))
saveRDS(x,"/home/claude/bryanchavez03/saywa/inst/extdata/agua.rds",compress="xz"); cat(file.size("/home/claude/bryanchavez03/saywa/inst/extdata/agua.rds"),"\n")
