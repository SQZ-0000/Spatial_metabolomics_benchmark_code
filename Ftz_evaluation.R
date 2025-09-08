
setwd("D:/projects/SM_project/data/RData/")
save(list = ls(),file = "0623.RData")
save(list = ls(),file = "0712.RData")
save(list = ls(),file = "gc.RData")

library(ggplot2)
library(ggpubr)
library(ggsignif)
library(reshape2)
library(scales)
library(ggpubr)
library(RColorBrewer)
library(dplyr)
library(purrr)
library(tibble) 
setwd("D:/projects/SM_project/data/RData/")
load("0623.RData")
load("0712.RData")
load("gc.RData")
setwd("D:/projects/SM_project/data/R_ana_rds/")
MCAR_cosine_all_2  <- readRDS("MCAR_cosine_all_19_data.rds")
MCAR_NRMSE_all  <- readRDS("MCAR_NRMSE_all_19_data.rds")
MCAR_Pearson_all  <- readRDS("MCAR_Pearson_all_19_data.rds")
MCAR_ProSS_all  <- readRDS("MCAR_ProSS_all_19_data.rds")
MCAR_cosine_all<-MCAR_cosine_all[MCAR_cosine_all$method != "Zero",]
MCAR_NRMSE_all<-MCAR_NRMSE_all[MCAR_NRMSE_all$method != "Zero",]
MCAR_Pearson_all<-MCAR_Pearson_all[MCAR_Pearson_all$method != "Zero",]
MCAR_ProSS_all<-MCAR_ProSS_all[MCAR_ProSS_all$method != "Zero",]
gcn_table=read.table(file = "D:/projects/SM_project/result/all_datasets_imputation_metrics_2.csv",
                     sep = ',',header = T)
gcn_table_class=c(rep("dataset_1_1",6),rep("dataset_1_2",6),
                  rep("dataset_1_3",6),rep("dataset_2_1",6),
                  rep("dataset_2_2",6),rep("dataset_2_3",6),
                  rep("dataset_3_1",6),rep("dataset_3_2",6),
                  rep("dataset_3_3",6),rep("dataset_3_4",6),
                  rep("dataset_3_5",6),rep("dataset_4_1",6),
                  rep("dataset_4_2",6),rep("dataset_4_3",6),
                  rep("dataset_5_1",6),rep("dataset_5_2",6),
                  rep("dataset_5_3",6),rep("dataset_5_4",6),
                  rep("dataset_5_5",6))
gcn_organization=c(rep("mouse_brain",18),rep("pennycress_seed",18),
                  rep("mouse_liver",30),rep("human_kidney_1",18),
                  rep("human_kidney_2",30))
gcn_table$dataset_class=gcn_table_class
gcn_table$Species_organization=gcn_organization
gcn_table$method=rep("gcn",114)
names(gcn_table)[names(gcn_table) == "data_dropout_rate"] <- "Miss_Prop"
names(gcn_table)[names(gcn_table) == "sample"] <- "dataset_class"

names(gcn_table)[names(gcn_table) == "nrmse"] <- "NRMSE"
names(gcn_table)[names(gcn_table) == "pearson"] <- "Pearson"
names(gcn_table)[names(gcn_table) == "Pca_ProSS"] <- "PCA_ProSS"
gcn_NRMSE=gcn_table[,c(2,12,13,14,8)]
gcn_cosine=gcn_table[,c(2,12,13,14,10)]
gcn_pearson=gcn_table[,c(2,12,13,14,9)]
gcn_Pca_ProSS=gcn_table[,c(2,12,13,14,11)]
MCAR_cosine_all=rbind(MCAR_cosine_all,gcn_cosine)
MCAR_Pearson_all=rbind(MCAR_Pearson_all,gcn_pearson)
MCAR_NRMSE_all=rbind(MCAR_NRMSE_all,gcn_NRMSE)
MCAR_ProSS_all=rbind(MCAR_ProSS_all,gcn_Pca_ProSS)
MCAR_NRMSE_rf=subset(MCAR_NRMSE_all,MCAR_NRMSE_all$method=="RF")

MCAR_NRMSE_all <- MCAR_NRMSE_all %>%
  mutate(
    method = factor(method, levels = desired_order)
  )
MCAR_NRMSE_all$method=factor(MCAR_NRMSE_all$method,
                             levels =c("RF","SVD","gcn","kNN" ,
                                       "Mean" ,"Median","MAI1",
                                       "HM"))

my_comparisons <- list(c("RF", "SVD"),
                       c("RF", "gcn"),
                       c("RF", "kNN"), 
                       c("RF", "Mean"),
                       c("RF", "Median"),
                       c("RF", "MAI1"),
                       c("RF", "HM"))
colors_l=c("#C7CEFC","#CDB4DB","#F7C8DC" ,
           "#76BAE0","#ADA795","#FFF5CC","#6A98F1",
           "#EBEBEB")
p1=ggplot(data = MCAR_NRMSE_all,
       aes(x = method,  y =as.numeric(NRMSE),fill=method)) +
  stat_boxplot(geom ='errorbar',alpha =1, 
               width = 0.15,lwd=0.7) +  
  geom_boxplot(width = 0.4,  alpha =1,colour="black",
               outlier.alpha=0,lwd=0.9,fatten=0.9)+
  coord_cartesian(ylim = c(0.05, 1.3))+
  theme_minimal()+
  scale_fill_manual(values = colors_l)+
  labs(x = "Imputation methods",
       y="NRMSE")+
  theme(axis.line=element_line(arrow=arrow(length=unit(0.2,"cm"),
                                           type="closed"),
                               linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))
p1
setwd("D:/projects/SM_project/figures/0623/")
ggsave(filename = "nrmse_methods_p.pdf",
       plot =p1,width =8, height =4)
p2=ggplot(data = MCAR_NRMSE_all,
       aes(x = method,  y =as.numeric(NRMSE),fill=method)) +
  stat_boxplot(geom ='errorbar',alpha =1, 
               width = 0.2,lwd=0.8) +  
  geom_boxplot(width = 0.4,  alpha =1,colour="black",
               outlier.alpha=0,lwd=0.9,fatten=0.9)+
  coord_cartesian(ylim = c(0, 1.3))+
  theme_light()+
  scale_fill_manual(values = colors_l)+
  labs(x = "",y="NRMSE")+
  facet_wrap(~ Miss_Prop, nrow = 2, scales = "free_x") +
  theme(axis.line=element_line(linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))
p2
ggsave(filename = "nrmse_missporp_p.pdf",
       plot =p2,width =24, height =9)

MCAR_cosine_all$method=factor(MCAR_cosine_all$method,
                             levels =c("RF","SVD","gcn","kNN" ,
                                       "Mean" ,"Median","MAI1",
                                       "HM"))

p3=ggplot(data =  MCAR_cosine_all,
          aes(x = method,  y =as.numeric(cosine),fill=method)) +
  stat_boxplot(geom ='errorbar',alpha =1, 
               width = 0.2,lwd=0.8) +  
  geom_boxplot(width = 0.4,  alpha =1,colour="black",
               outlier.alpha=0,lwd=0.9,fatten=0.9)+
  theme_minimal()+
  scale_fill_manual(values =colors_l)+
  coord_cartesian(ylim = c(0.35, 1))+
  labs(x = "",y="cosine")+
  theme(axis.line=element_line(arrow=arrow(length=unit(0.2,"cm"),
                                           type="closed"),
                               linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))
p3
ggsave(filename = "cosine_methods_p.pdf",
       plot =p3,width =8, height =4)
p4=ggplot(data =  MCAR_cosine_all,
          aes(x = method,  y =as.numeric(cosine),fill=method)) +
  stat_boxplot(geom ='errorbar',alpha =1, 
               width = 0.2,lwd=0.8) +  
  geom_boxplot(width = 0.4,  alpha =1,colour="black",
               outlier.alpha=0,lwd=0.9,fatten=0.9)+
  coord_cartesian(ylim = c(0.4, 1))+
  theme_light()+
  scale_fill_manual(values = colors_l)+
  labs(x = "",y="cosine")+
  facet_wrap(~ Miss_Prop, nrow = 2, scales = "free_x") +
  theme(axis.line=element_line(linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))
p4
ggsave(filename = "cosine_missporp_p.pdf",
       plot =p4,width =24, height =10)
MCAR_Pearson_all$method=factor(MCAR_Pearson_all$method,
                              levels =c("RF","SVD","gcn","kNN" ,
                                        "Mean" ,"Median","MAI1",
                                        "HM"))

p5=ggplot(data = MCAR_Pearson_all,
          aes(x = method,  y =as.numeric(Pearson),fill=method)) +
  stat_boxplot(geom ='errorbar',alpha =1, 
               width = 0.2,lwd=0.8) +  
  geom_boxplot(width = 0.4,  alpha =1,colour="black",
               outlier.alpha=0,lwd=0.9,fatten=0.9)+
  coord_cartesian(ylim = c(0.3, 1))+
  theme_minimal()+
  scale_fill_manual(values =colors_l)+
  labs(x = "",y="Pearson")+
  theme(axis.line=element_line(arrow=arrow(length=unit(0.2,"cm"),
                                           type="closed"),
                               linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))
p5
ggsave(filename = "pearson_methods_p.pdf",
       plot =p5,width =8, height =4)
p6=ggplot(data = MCAR_Pearson_all,
          aes(x = method,  y =as.numeric(Pearson),fill=method)) +
  stat_boxplot(geom ='errorbar',alpha =1, 
               width = 0.2,lwd=0.8) +  
  geom_boxplot(width = 0.4,  alpha =1,colour="black",
               outlier.alpha=0,lwd=0.9,fatten=0.9)+
  coord_cartesian(ylim = c(0.3, 1))+
  theme_light()+
  scale_fill_manual(values = colors_l)+
  labs(x = "",y="Pearson")+
  facet_wrap(~ Miss_Prop, nrow = 2, scales = "free_x") +
  theme(axis.line=element_line(linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))
p6
ggsave(filename = "pearson_missporp_p.pdf",
       plot =p6,width =24, height =10)

#MCAR_NRMSE_all$method[MCAR_NRMSE_all$method == "MAI1"] <- "MAI"
# 取出所有方法
methods <- unique(MCAR_cosine_all$method)

# 两两组合，分别跑检验并计算中位数
pairwise_results_cosine <- combn(methods, 2, simplify = FALSE) %>%
  map_dfr(function(m_pair) {
    # 只保留当前这对方法的数据
    df_pair <- MCAR_cosine_all %>%
      filter(method %in% m_pair)
    

    method1_median <- df_pair %>%
      filter(method == m_pair[1]) %>%
      pull(cosine) %>%
      median(na.rm = TRUE)
    
    method2_median <- df_pair %>%
      filter(method == m_pair[2]) %>%
      pull(cosine) %>%
      median(na.rm = TRUE)
    
    # 非配对 Wilcoxon 检验
    wt <- wilcox.test(
      cosine ~ method,
      data   = df_pair,
      exact  = FALSE )
    
    # 返回一行 tibble，列名即 method1_median 和 method2_median
    tibble(method1         = m_pair[1],
           method1_median  = method1_median,
           method2         = m_pair[2],
           method2_median  = method2_median,
           p_value         = wt$p.value
    )})


setwd("D:/projects/SM_project/table/")
write.table(as.data.frame(pairwise_results_cosine),
            file = "cosine_test.txt", sep = "\t",row.names = F)

custom_colors <- c("dataset_1_1"="#FFF9C4",
                   "dataset_1_2"="#FFEB3B",
                   "dataset_1_3"="#FBC02D",
                   "dataset_2_1"= "#E1BEE7",
                   "dataset_2_2"= "#BA68C8",
                   "dataset_2_3"= "#7B1FA2",
                   "dataset_3_1"= "#FFE4EC",
                   "dataset_3_2"= "#FFB6C1",
                   "dataset_3_3"= "#FF8FAB",
                   "dataset_3_4"= "#F06292",
                   "dataset_3_5"= "#C2185B",
                   "dataset_4_1" = "#C8E6C9",
                   "dataset_4_2" = "#81C784",
                   "dataset_4_3" = "#388E3C",
                   "dataset_5_1"= "#E0F7FA",
                   "dataset_5_2"= "#B3E5FC",
                   "dataset_5_3"= "#4FC3F7",
                   "dataset_5_4"= "#0288D1",
                   "dataset_5_5"= "#01579B")
MCAR_NRMSE_knn=subset(MCAR_NRMSE_all,
                     MCAR_NRMSE_all$method=="kNN")
p=ggplot(MCAR_NRMSE_knn, 
            aes(x =Miss_Prop,
                y = NRMSE,
                color = dataset_class)) +
  geom_line(linetype = "solid",
            linewidth = 0.9) +
  geom_point(shape=19,size = 2.8) +
  scale_color_manual(values = custom_colors,
                     guide  = guide_legend(ncol = 2,
                                           byrow = TRUE)) +
  labs(title = "KNN",
       x = "Miss proportion",
       y = "NRMSE") +
  scale_x_continuous(breaks = c(0.1,0.2,0.3,0.4,0.5,0.6))+
  theme_minimal()+
  theme(axis.line=element_line(arrow=arrow(length=unit(0.2,"cm"),
                                           type="closed"),
                               linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =13.5),
        legend.key.size = unit(0.8, 'cm'),
        axis.text = element_text(size = 13),
        legend.text= element_text(size = 10))
p
ggsave(filename = "MCAR_NRMSE_knn.pdf",
       plot =p,width =8, height =3.5)
library(tidyverse)
MCAR_NRMSE_avg  <- MCAR_NRMSE_all %>%
  group_by(Miss_Prop, method) %>%             
  summarise(avg_value = mean(NRMSE, na.rm = TRUE), .groups = "drop") 
MCAR_NRMSE_avg=subset(MCAR_NRMSE_avg,MCAR_NRMSE_avg$method!="HM")
ggplot(MCAR_NRMSE_avg , 
       aes(x =Miss_Prop,
           y = avg_value,
           color = method)) +
  geom_line(linetype = "solid",
            linewidth = 1) +
  geom_point(shape=19,size = 3) +
  scale_color_manual(values = colors_l) +
  labs(title = "All methods",
       x = "Miss proportion",
       y = "Average NRMSE") +
  scale_x_continuous(breaks = c(0.1,0.2,0.3,0.4,0.5,0.6))+
  theme_minimal()+
  theme(axis.line=element_line(arrow=arrow(length=unit(0.2,"cm"),
                                           type="closed"),
                               linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =13.5),
        legend.key.size = unit(0.8, 'cm'),
        axis.text = element_text(size = 13),
        legend.text= element_text(size = 10))

###minmax_scale
minmax_scale <- function(x, a = 0, b = 1) {
  x_min <- min(x, na.rm = TRUE)
  x_max <- max(x, na.rm = TRUE)
  (b - a) * (x - x_min) / (x_max - x_min) + a
}

# 使用示例
library(dplyr)
MCAR_NRMSE_all_1 = MCAR_NRMSE_all 

MCAR_NRMSE_all_nn <- MCAR_NRMSE_all_1 |>
  group_by(method) |>
  mutate(NRMSE_median= median(NRMSE, na.rm = TRUE)) |>
  ungroup()|>
  select(method,NRMSE_median) |>
  unique()
MCAR_NRMSE_all_nn$NRMSE_median=round(MCAR_NRMSE_all_nn$NRMSE_median,2)
MCAR_NRMSE_all_nn$minmax_NRMSE=minmax_scale(MCAR_NRMSE_all_nn$NRMSE_median)


MCAR_cosine_all_nn <- MCAR_cosine_all |>
  group_by(method) |>
  mutate(cosine_median= median(cosine, na.rm = TRUE)) |>
  ungroup()|>
  select(method,cosine_median) |>
  unique()
MCAR_cosine_all_nn$cosine_median=round(MCAR_cosine_all_nn$cosine_median,2)
MCAR_cosine_all_nn$minmax_cosine=minmax_scale(MCAR_cosine_all_nn$cosine_median)

MCAR_Pearson_all_nn <- MCAR_Pearson_all |>
  group_by(method) |>
  mutate(Pearson_median= median(Pearson, na.rm = TRUE)) |>
  ungroup()|>
  select(method,Pearson_median) |>
  unique()
MCAR_Pearson_all_nn$Pearson_median=round(MCAR_Pearson_all_nn$Pearson_median,2)
MCAR_Pearson_all_nn$minmax_Pearson=minmax_scale(MCAR_Pearson_all_nn$Pearson_median)
index_minmax=MCAR_NRMSE_all_nn %>% inner_join(MCAR_Pearson_all_nn,
                                              by="method")

index_minmax=index_minmax %>% inner_join(MCAR_cosine_all_nn,
                                              by="method")
index_minmax
saveRDS(index_minmax,
        file = "D:/projects/SM_project/data/R_ana_rds/index_minmax.rds")
####Cluster figure####
save(list = ls(),file = "otherdataforcluster.Rdata")

setwd("D:/projects/SM_project/data/RData/")
load("otherdataforcluster.Rdata")

library(Seurat)
library(dplyr)
library(ggplot2)
library(cluster)        # silhouette
library(factoextra)     # fviz_nbclust 等可视化
library(clusterCrit)    # 内部评估指标
library(ggpubr)
ReadSM_mtx <-function(mtx.file, assay = "SM",
                      verbose = TRUE){
  if ("x" %in% colnames(mtx.file) && "y" %in% colnames(mtx.file)) {
    coords <- mtx.file[c("x","y")]
    coords$x_coord <- coords$x
    coords$y_coord <- coords$y
    coords <- coords[c("x_coord","y_coord")]
    
    mtx.file <-  mtx.file[, !(names(mtx.file) %in% c("x", "y"))]
    
  } else {
    stop("X and Y Tissue coordinates not found. Expecting columns 'x' and 'y'")
  }
  
  barcodes <- paste0(coords$x_coord, "_", coords$y_coord)
  
  rownames(mtx.file) <- barcodes
  rownames(coords) <- barcodes
  
  seuratobj <- Seurat::CreateSeuratObject(t(mtx.file), 
                                          assay = assay)
  
  
  for (name in colnames(coords)){
    seuratobj <- Seurat::AddMetaData(seuratobj,
                                     col.name = name,
                                     metadata = coords[[name]])
  }
  
  
  ## Add spatial data
  cents <- SeuratObject::CreateCentroids(data.frame(x = coords[["x_coord"]],
                                                    y = coords[["y_coord"]],
                                                    cell = rownames(coords)))
  
  segmentations.data <- list(
    "centroids" = cents
  )
  
  coords <- SeuratObject::CreateFOV(
    coords = segmentations.data,
    type = c("centroids"),
    molecules = NULL,
    assay = assay
  )
  seuratobj[["fov"]] <- coords
  seuratobj[[assay]]@meta.data$mz_names <- rownames(seuratobj)
  return(seuratobj)
}



setwd("D:/projects/SM_project/data/cluster_Data/")
Brain01_88_rf  <- readRDS("Brain01_88_r8_rf.rds")

Brain01_88_SVD  <- readRDS("Brain01_88_r8_SVD.rds")
Brain01_88_knn  <- readRDS("Brain01_88_r8_knn.rds")
Brain01_88_Mean  <- readRDS("Brain01_88_r8_Mean.rds")
Brain01_88_Median  <- readRDS("Brain01_88_r8_Median.rds")
Brain01_88_HM  <- readRDS("Brain01_88_r8_HM.rds")
Brain01_88_MAI  <- readRDS("Brain01_88_r8_MAI.rds")
Brain01_88_gcn=read.table(file = "Brain01_88_r8_gcn.txt",
                          header = T,sep = "\t")
Brain01_88_ori=read.table(file = "Brain01_88_r8_withspot.txt",
                          header = T,sep = "\t")
Brain01_88_MAI=Brain01_88_MAI[[1]]
Brain01_88_MAI=t(Brain01_88_MAI)%>%as.data.frame()

test_locs_1=data.frame(x=Brain01_88_gcn$x,y=Brain01_88_gcn$y)
Brain01_88_rf=cbind(test_locs_1,Brain01_88_rf)
Brain01_88_SVD=cbind(test_locs_1,Brain01_88_SVD)
Brain01_88_knn=cbind(test_locs_1,Brain01_88_knn)
Brain01_88_Mean=cbind(test_locs_1,Brain01_88_Mean)
Brain01_88_Median =cbind(test_locs_1,Brain01_88_Median )
Brain01_88_HM  =cbind(test_locs_1,Brain01_88_HM  )
Brain01_88_MAI =cbind(test_locs_1,Brain01_88_MAI)
Brain01_88_gcn =cbind(test_locs_1,Brain01_88_gcn)
colnames(Brain01_88_MAI)=colnames(Brain01_88_knn)
seobj_Brain01_88_rf=ReadSM_mtx(Brain01_88_rf)
seobj_Brain01_88_ori=ReadSM_mtx(Brain01_88_ori)
seobj_Brain01_88_SVD=ReadSM_mtx(Brain01_88_SVD)
seobj_Brain01_88_knn=ReadSM_mtx(Brain01_88_knn)
seobj_Brain01_88_Mean=ReadSM_mtx(Brain01_88_Mean)
seobj_Brain01_88_Median =ReadSM_mtx(Brain01_88_Median )
seobj_Brain01_88_HM =ReadSM_mtx(Brain01_88_HM)
seobj_Brain01_88_MAI  =ReadSM_mtx(Brain01_88_MAI)
seobj_Brain01_88_gcn  =ReadSM_mtx(Brain01_88_gcn)
all_vars <- ls(pattern = "^seobj_Brain01_88_")
all_vars <- c("seobj_Brain01_88_MAI")
methods <- sub(".*_(.+)$", "\\1", all_vars )
setwd("D:/projects/SM_project/result/Mouse_brain_cluster/")
res=c(0.05,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1,1.5,1.8,2)

#index_all=list()
for (num in 1:length(all_vars)){
  meth=methods[num]
  var=all_vars[num]
  data=get(var)
  for(r in 1:length(res)){
    re=res[r]
    for (a in 1:3){
      combined.data <- NormalizeData(data,
                                     verbose = FALSE)
      combined.data <- FindVariableFeatures(combined.data, 
                                            verbose = FALSE)
      combined.data <- ScaleData(combined.data, 
                                 verbose = FALSE)
      combined.data <- RunPCA(combined.data, npcs = 30,
                              reduction.name = "spt.pca",
                              verbose = FALSE)
      combined.data <- FindNeighbors(combined.data, dims = 1:30, 
                                     reduction = "spt.pca",
                                     verbose = FALSE)
      combined.data <- RunUMAP(combined.data, dims = 1:30, 
                               reduction = "spt.pca", 
                               reduction.name = "spt.umap", 
                               verbose = FALSE)
      combined.data <- FindClusters(combined.data, 
                                    resolution = re, 
                                    cluster.name = "ST_clusters",
                                    algorithm=a,
                                    verbose = FALSE)
      md=data.frame(x=combined.data@meta.data$x_coord,
                    y=combined.data@meta.data$y_coord,
                    cluster=combined.data@meta.data$ST_clusters) 
      color_palette <- colorRampPalette(custom_colors)(length(unique(md$cluster)))
      p=ggplot(md, 
               aes(x = as.numeric(x),
                   y = as.numeric(y),
                   color = cluster)) +
        geom_point(size = 1.5, alpha = 1) +  
        theme_minimal() +                  
        labs(title = "", x = "", y = "") + 
        scale_color_manual(values = color_palette)+
        theme(text = element_text(size =13.5),
              legend.key.size = unit(0.8, 'cm'),
              axis.text = element_text(size = 15),
              legend.text= element_text(size = 12))
      filename=paste0(meth,"_","algo","_",a,"_","res_",re,".svg")
      ggsave(filename =filename, plot =p,
             width = 10.5, height = 7)
      sil_1 <- silhouette(as.integer(combined.data@active.ident),
                          dist(t(combined.data@assays$SM$scale.data)))
      silind= mean(sil_1[, "sil_width"])
      int_criteria <- intCriteria(
        as.matrix(t(combined.data@assays$SM$scale.data)),
        as.integer(combined.data@active.ident),
        c("Calinski_Harabasz", "Davies_Bouldin"))
      index=data.frame(res=re,imp_method=meth,
                       cluster_algo=a, silind=silind,
                       Calinski_Harabasz=int_criteria$calinski_harabasz,
                       Davies_Bouldin=int_criteria$davies_bouldin)
      index_all=rbind(index,index_all)
    }
  }
}
all_vars
res=c(0.4)
for (num in 1:length(all_vars)){
  meth=methods[num]
  var=all_vars[num]
  data=get(var)
  for(r in 1:length(res)){
    re=res[r]
    for (a in 3:3){
      combined.data <- NormalizeData(data,
                                     verbose = FALSE)
      combined.data <- FindVariableFeatures(combined.data, 
                                            verbose = FALSE)
      combined.data <- ScaleData(combined.data, 
                                 verbose = FALSE)
      combined.data <- RunPCA(combined.data, npcs = 30,
                              reduction.name = "spt.pca",
                              verbose = FALSE)
      combined.data <- FindNeighbors(combined.data, dims = 1:30, 
                                     reduction = "spt.pca",
                                     verbose = FALSE)
      combined.data <- RunUMAP(combined.data, dims = 1:30, 
                               reduction = "spt.pca", 
                               reduction.name = "spt.umap", 
                               verbose = FALSE)
      combined.data <- FindClusters(combined.data, 
                                    resolution = re, 
                                    cluster.name = "ST_clusters",
                                    algorithm=a,
                                    verbose = FALSE)
      md=data.frame(x=combined.data@meta.data$x_coord,
                    y=combined.data@meta.data$y_coord,
                    Cluster=combined.data@meta.data$ST_clusters) 
      color_palette <- colorRampPalette(custom_colors)(length(unique(md$Cluster)))
      p=ggplot(md, 
               aes(x = as.numeric(x),
                   y = as.numeric(y),
                   color = Cluster)) +
        geom_point(size = 1.5, alpha = 1,
                   shape =15) +  
        theme_minimal() +                  
        labs(title = "", x = "", y = "") + 
        scale_color_manual(values = color_palette)+
        theme(legend.key.size = unit(1.2, 'cm'),
              panel.grid.major.x = element_blank(),
              panel.grid.minor.y = element_blank(),
              panel.grid.major.y = element_blank(),
              panel.grid.minor.x = element_blank(),
              axis.text.x   = element_blank(),
              axis.text.y   = element_blank(),
              panel.background = element_rect(fill = "white", colour = NA),
              plot.background  = element_rect(fill = "white", colour = NA),
              legend.text= element_text(size = 22),
              legend.title = element_text(size = 23))+
        guides(color = guide_legend(override.aes = list(size = 10)))
      filename=paste0("Brain01",meth,"_","algo","_",a,"_","res_",re,".tiff")
      ggsave(filename =filename, plot =p,dpi  = 300,compression = "lzw",  
             width =10.3, height = 6.9)
    }
  }
}


p
ggsave(filename ="test.tiff", plot =p,dpi  = 300,compression = "lzw",  
       width =10.3, height = 6.9)



color_palette <- colorRampPalette(custom_colors)(length(unique(index_all$res)))
index_all_1=index_all
saveRDS(index_all_1, file = "D:/projects/SM_project/result/Brain_index_all.rds")
index_all_1$res=as.factor(index_all_1$res)
index_all_1$imp_method=as.factor(index_all_1$imp_method)
index_all$imp_method <- factor(index_all$imp_method,
                               levels = c("ori", "Mean", "Median", 
                                          "HM", "MAI",
                                          "knn","SVD","gcn","rf"))
library(dplyr)
library(purrr)
library(tibble) 

# 取出所有方法
methods <- unique(index_all_sub$imp_method)

# 两两组合，分别跑检验并计算中位数
pairwise_results_CH <- combn(methods, 2, simplify = FALSE) %>%
  map_dfr(function(m_pair) {
    # 只保留当前这对方法的数据
    df_pair <- index_all_sub %>%
      filter(imp_method %in% m_pair)
    
    # 计算各自的 median(silind)
    method1_median <- df_pair %>%
      filter(imp_method == m_pair[1]) %>%
      pull(Calinski_Harabasz) %>%
      median(na.rm = TRUE)
    
    method2_median <- df_pair %>%
      filter(imp_method == m_pair[2]) %>%
      pull(Calinski_Harabasz) %>%
      median(na.rm = TRUE)
    
    # 非配对 Wilcoxon 检验
    wt <- wilcox.test(
      Calinski_Harabasz ~ imp_method,
      data   = df_pair,
      exact  = FALSE )
    
    # 返回一行 tibble，列名即 method1_median 和 method2_median
    tibble(method1         = m_pair[1],
      method1_median  = method1_median,
      method2         = m_pair[2],
      method2_median  = method2_median,
      p_value         = wt$p.value
    )})


View(pairwise_results_CH)

write.table(as.data.frame(pairwise_results),
            file = "Brain_si_test.txt", sep = "\t",row.names = F)
vals <- c(0.1, 0.2, 0.3, 0.4, 0.5,0.6,0.7,0.8,0.9)
index_all_sub <- index_all[index_all$res %in% vals, ]
index_all_algo1=subset(index_all_sub,index_all_sub$cluster_algo=="1")
index_all_algo2=subset(index_all_sub,index_all_sub$cluster_algo=="2")
index_all_algo3=subset(index_all_sub,index_all_sub$cluster_algo=="3")
my_comparisons <- list( c("ori", "Mean"),
                        c("ori", "Median"),
                        c("ori", "HM"),
                        c("ori", "MAI"),
                        c("ori", "knn"),
                        c("ori", "SVD"),
                        c("ori", "gcn"),
                        c("ori", "rf"))
#silind(-1,1 1 is good);label.y = c(0.16,0.18,0.20,0.22,0.24,0.26,0.28,0.3)
#Calinski_Harabasz high better; label.y = c(4000,4300,4600,4900,5200,5500,5900,6100);coord_cartesian(ylim = c(1200, 6600)) 
#Davies_Bouldin smaller is better
#silind algo1 silind label.y = c(0.15,0.165,0.18,0.195,0.21,0.225,0.24,0.255)) + coord_cartesian(ylim = c(0.05, 0.27)) +
setwd("D:/projects/SM_project/figures/0623/")
p=ggplot(data  = index_all_sub,
         aes(x = imp_method, 
             y =silind,
             fill= imp_method)) +  
  geom_hline(data = index_all_sub %>% 
               filter(imp_method == "ori") %>% 
               summarise(med = median(silind, 
                                      na.rm = TRUE)),
             aes(yintercept = med),
             linetype = "dashed",
             colour   = "gray40",
             size     = 0.8 ) +
  stat_boxplot(geom ='errorbar',alpha =1, 
               width = 0.15,lwd=0.7) +  
  geom_boxplot(width = 0.4,  alpha =1,colour="black",
               outlier.alpha=0,lwd=0.9,fatten=0.9)+
#  stat_compare_means(comparisons = my_comparisons,paired=F,
  #                    method="wilcox.test",
  #                    method.args = list(exact = FALSE),
  #             label.y = c(4000,4300,4590,4800,
  #             5100,5300,5500,5780)) +
  coord_cartesian(ylim = c(0.05, 0.18) )+
  theme_minimal()+
  scale_fill_manual(values = custom_colors)+
  labs(x = "Imputation methods",
       y="Silhouette_Coefficient")+
  theme(axis.line=element_line(arrow=arrow(length=unit(0.2,"cm"),
                                           type="closed"),
                               linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))
p
ggsave(filename ="Brain_sil_ind.pdf",
       plot =p, width = 8.5, height =4)


index_rf=subset(index_all_1,index_all_1$imp_method=="rf")
index_rf$cluster_algo=as.factor(index_rf$cluster_algo)
index_rf_al1=subset(index_rf,index_rf$cluster_algo=="1")
index_svd=subset(index_all_1,index_all_1$imp_method=="SVD")
ggplot(index_rf, aes(x = res, y = silind, 
                     fill = cluster_algo)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  labs(x = "Res", y = "Silhouette Index", fill = "Algorithm") +
  theme_minimal()+
  scale_fill_manual(values =c("#DBE8F8","#C7CEFC","#A7C1E2"))+
  theme(axis.line=element_line(arrow=arrow(length=unit(0.2,"cm"),
                                           type="closed"),
                               linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))

#
custom_colors <- c( "#F27794","#C7CEFC","#CDB4DB","#F7C8DC" ,
                    "#76BAE0","#ADA795","#FFF5CC","#6A98F1",
                    "#EBEBEB", "#EBBED3", "#A7C1E2", "#E0D9D7",
                    "#DBE8F8","#B8396B",   "#8C4F66","#FBDECC",
                     "#AA9EB6", "#ECC9A8","#85A7BA", 
                    "#659BBB",  
                    "#635B3A","#3F3824")
#
setwd("D:/projects/SM_project/data/cluster_Data/")
seedwt_2_rf  <- readRDS("seedwt_2_r8_rf.rds")
seedwt_2_SVD  <- readRDS("seedwt_2_r8_SVD.rds")
seedwt_2_knn  <- readRDS("seedwt_2_r8_knn.rds")
seedwt_2_Mean <- readRDS("seedwt_2_r8_Mean.rds")
seedwt_2_Median <- readRDS("seedwt_2_r8_Median.rds")
seedwt_2_HM <- readRDS("seedwt_2_r8_HM.rds")
seedwt_2_gcn =read.table(file = "seedwt_2_r8_gcn.txt",
                         header = T,sep = "\t")
seedwt_2_ori=read.table(file = "seedwt_2_r8_withspot.txt",
                        header = T,sep = "\t")
seedwt_2_MAI <- readRDS("seedwt_2_r8_MAI.rds")
seedwt_2_MAI =seedwt_2_MAI [[1]]
seedwt_2_MAI =t(seedwt_2_MAI )%>%as.data.frame()

test_locs_2=data.frame(x=seedwt_2_gcn$x,y=seedwt_2_gcn$y)
seedwt_2_rf=cbind(test_locs_2,seedwt_2_rf)
seedwt_2_SVD=cbind(test_locs_2,seedwt_2_SVD)
seedwt_2_knn=cbind(test_locs_2,seedwt_2_knn)
seedwt_2_MAI=cbind(test_locs_2,seedwt_2_MAI)
colnames(seedwt_2_MAI )=colnames(seedwt_2_knn)
seedwt_2_Mean=cbind(test_locs_2,seedwt_2_Mean)
seedwt_2_Median=cbind(test_locs_2,seedwt_2_Median)
seedwt_2_HM = cbind(test_locs_2,seedwt_2_HM)
seobj_seedwt_2_rf = ReadSM_mtx(seedwt_2_rf)
seobj_seedwt_2_ori = ReadSM_mtx(seedwt_2_ori)
seobj_seedwt_2_SVD = ReadSM_mtx(seedwt_2_SVD)
seobj_seedwt_2_knn = ReadSM_mtx(seedwt_2_knn)
seobj_seedwt_2_Mean = ReadSM_mtx(seedwt_2_Mean)
seobj_seedwt_2_Median = ReadSM_mtx(seedwt_2_Median)
seobj_seedwt_2_MAI = ReadSM_mtx(seedwt_2_MAI)
seobj_seedwt_2_HM = ReadSM_mtx(seedwt_2_HM)
seobj_seedwt_2_gcn = ReadSM_mtx(seedwt_2_gcn)
all_vars <- ls(pattern = "^seobj_seedwt_2")
all_vars <- c("seobj_seedwt_2_MAI")
methods <- sub(".*_(.+)$", "\\1", all_vars )
setwd("D:/projects/SM_project/result/seed2/")
res=c(0.1, 0.2, 0.3, 0.4, 0.5,0.6,0.7,0.8,0.9)
#index_all_seed_1=index_all_seed
index_all_seed=list()

for (num in 1:length(all_vars)){
  meth=methods[num]
  var=all_vars[num]
  data=get(var)
  for(r in 1:length(res)){
    re=res[r]
    for (a in 1:3){
      combined.data <- NormalizeData(data,
                                     verbose = FALSE)
      combined.data <- FindVariableFeatures(combined.data, 
                                            verbose = FALSE)
      combined.data <- ScaleData(combined.data, 
                                 verbose = FALSE)
      combined.data <- RunPCA(combined.data, npcs = 10,
                              reduction.name = "spt.pca",
                              verbose = FALSE)
      combined.data <- FindNeighbors(combined.data, dims = 1:10, 
                                     reduction = "spt.pca",
                                     verbose = FALSE)
      combined.data <- RunUMAP(combined.data, dims = 1:10, 
                               reduction = "spt.pca", 
                               reduction.name = "spt.umap", 
                               verbose = FALSE)
      combined.data <- FindClusters(combined.data, 
                                    resolution = re, 
                                    cluster.name = "ST_clusters",
                                    algorithm=a,
                                    verbose = FALSE)
      md=data.frame(x=combined.data@meta.data$x_coord,
                    y=combined.data@meta.data$y_coord,
                    cluster=combined.data@meta.data$ST_clusters) 
      color_palette <- colorRampPalette(custom_colors)(length(unique(md$cluster)))
      p=ggplot(md, 
               aes(x = as.numeric(x),
                   y = as.numeric(y),
                   color = cluster)) +
        geom_point(size = 1.5, alpha = 1) +  
        theme_minimal() +                  
        labs(title = "", x = "", y = "") + 
        scale_color_manual(values = color_palette)+
        theme(text = element_text(size =13.5),
              legend.key.size = unit(0.8, 'cm'),
              axis.text = element_text(size = 15),
              legend.text= element_text(size = 12))
      filename=paste0(meth,"_","algo","_",a,"_","res_",re,".svg")
      ggsave(filename =filename, plot =p,
             width = 6, height =6.5)
      sil_1 <- silhouette(as.integer(combined.data@active.ident),
                          dist(t(combined.data@assays$SM$scale.data)))
      silind= mean(sil_1[, "sil_width"])
      int_criteria <- intCriteria(
        as.matrix(t(combined.data@assays$SM$scale.data)),
        as.integer(combined.data@active.ident),
        c("Calinski_Harabasz", "Davies_Bouldin"))
      index=data.frame(res=re,imp_method=meth,
                       cluster_algo=a, silind=silind,
                       Calinski_Harabasz=int_criteria$calinski_harabasz,
                       Davies_Bouldin=int_criteria$davies_bouldin)
      index_all_seed=rbind(index,index_all_seed)
    }
  }
}
custom_colors <- c( "#C7CEFC","#E0D9D7","#F7C8DC" 
                    ,"#FFF5CC","#CDB4DB","#AA9EB6")
res=c(0.2)
for (num in 1:length(all_vars)){
  meth=methods[num]
  var=all_vars[num]
  data=get(var)
  for(r in 1:length(res)){
    re=res[r]
    for (a in 3:3){
      combined.data <- NormalizeData(data,
                                     verbose = FALSE)
      combined.data <- FindVariableFeatures(combined.data, 
                                            verbose = FALSE)
      combined.data <- ScaleData(combined.data, 
                                 verbose = FALSE)
      combined.data <- RunPCA(combined.data, npcs = 10,
                              reduction.name = "spt.pca",
                              verbose = FALSE)
      combined.data <- FindNeighbors(combined.data, dims = 1:10, 
                                     reduction = "spt.pca",
                                     verbose = FALSE)
      combined.data <- RunUMAP(combined.data, dims = 1:10, 
                               reduction = "spt.pca", 
                               reduction.name = "spt.umap", 
                               verbose = FALSE)
      combined.data <- FindClusters(combined.data, 
                                    resolution = re, 
                                    cluster.name = "ST_clusters",
                                    algorithm=a,
                                    verbose = FALSE)
      md=data.frame(x=combined.data@meta.data$x_coord,
                    y=combined.data@meta.data$y_coord,
                    Cluster=combined.data@meta.data$ST_clusters) 
      color_palette <- colorRampPalette(custom_colors)(length(unique(md$Cluster)))
      p=ggplot(md, 
               aes(x = as.numeric(x),
                   y = as.numeric(y),
                   color = Cluster)) +
        geom_point(size = 1.5, alpha = 1,
                   shape =15) +  
        theme_minimal() +                  
        labs(title = "", x = "", y = "") + 
        scale_color_manual(values = color_palette)+
        theme(panel.grid.major.x = element_blank(),
              panel.grid.minor.y = element_blank(),
              panel.grid.major.y = element_blank(),
              panel.grid.minor.x = element_blank(),
              axis.text.x   = element_blank(),
              axis.text.y   = element_blank(),
              legend.key.size = unit(1.2, 'cm'),
              panel.background = element_rect(fill = "white", colour = NA),
              plot.background  = element_rect(fill = "white", colour = NA),
              legend.text= element_text(size = 22),
              legend.title = element_text(size = 23))+
        guides(color = guide_legend(override.aes = list(size = 10)))
      filename=paste0("seedwt_",meth,"_","algo","_",a,"_","res_",re,".tiff")
      ggsave(filename =filename, plot =p,
             dpi  = 300,compression = "lzw",  
             width = 4.8, height =5.3)
    }
  }
}




index_all_seed
index_all_seed$imp_method[ is.na(index_all_seed$imp_method) ] <- "gcn"
#silind(-1,1 1 is good);label.y = c(0.215,0.225,0.24,0.26,0.28,0.30,0.32,0.34)) coord_cartesian(ylim = c(0.09,0.35)) +
#Calinski_Harabasz high better;,label.y = c(1100,1200,1300,1400,1500,1600,1700,1800);coord_cartesian(ylim = c(300,2000)) +
#Davies_Bouldin smaller is better
saveRDS(index_all_seed_1, file = "D:/projects/SM_project/result/seed_index_all.rds")

index_all_seed_1=index_all_seed
index_all_seed_1$res=as.factor(index_all_seed_1$res)

index_all_seed_1$imp_method=as.factor(index_all_seed_1$imp_method)
index_all_seed$imp_method <- factor(index_all_seed$imp_method,
                                    levels = c("ori", "Mean", "Median", 
                                               "HM", "MAI",
                                               "knn","SVD","gcn","rf"))

index_all_seed_sub <- index_all_seed[index_all_seed$res %in% vals, ]
index_all_seed_algo1=subset(index_all_seed_sub,
                            index_all_seed_sub$cluster_algo=="1")
index_all_seed_algo2=subset(index_all_seed_sub,
                            index_all_seed_sub$cluster_algo=="2")
index_all_seed_algo3=subset(index_all_seed_sub,
                            index_all_seed_sub$cluster_algo=="3")
p=ggplot(data  = index_all_seed_algo3,
         aes(x = imp_method, 
             y =Calinski_Harabasz,
             fill= imp_method)) +  
  geom_hline(data = index_all_seed_algo3%>% 
               filter(imp_method == "ori") %>% 
               summarise(med = median(Calinski_Harabasz, 
                                      na.rm = TRUE)),
             aes(yintercept = med),
             linetype = "dashed",
             colour   = "gray40",
             size     = 0.8 ) +
  stat_boxplot(geom ='errorbar',alpha =1, 
               width = 0.15,lwd=0.7) +  
  geom_boxplot(width = 0.4,  alpha =1,colour="black",
               outlier.alpha=0,lwd=0.9,fatten=0.9)+
  #  stat_compare_means(comparisons = my_comparisons,paired=F,
  #                    method="wilcox.test",
  #                    method.args = list(exact = FALSE),
  #             label.y = c(4000,4300,4590,4800,
  #             5100,5300,5500,5780)) +
  coord_cartesian(ylim = c(450,1150) )+
  theme_minimal()+
  scale_fill_manual(values = custom_colors)+
  labs(x = "Imputation methods",
       y="Calinski_Harabasz")+
  theme(axis.line=element_line(arrow=arrow(length=unit(0.2,"cm"),
                                           type="closed"),
                               linewidth=0.5,
                               colour = "#362E3F"),
        text = element_text(size =21),
        legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.text = element_text(size =21),
        axis.text.x.bottom = element_text(size = 20),
        legend.text= element_text(size = 20))
p
ggsave(filename ="seed_CH_ind_algo3.pdf",
       plot =p, width = 8.5, height =4)
p
ggsave("D:/projects/SM_project/figures/0623/seed_sil_ind.pdf",
       plot =p, width = 8.6, height =6)



methods <- unique(index_all_seed_sub$imp_method)

# 两两组合，分别跑检验并计算中位数
pairwise_results_seed_ch <- combn(methods, 2, simplify = FALSE) %>%
  map_dfr(function(m_pair) {
    # 只保留当前这对方法的数据
    df_pair <- index_all_seed_sub %>%
      filter(imp_method %in% m_pair)
    
    # 计算各自的 median
    method1_median <- df_pair %>%
      filter(imp_method == m_pair[1]) %>%
      pull(Calinski_Harabasz) %>%
      median(na.rm = TRUE)
    
    method2_median <- df_pair %>%
      filter(imp_method == m_pair[2]) %>%
      pull(Calinski_Harabasz) %>%
      median(na.rm = TRUE)
    
    # 非配对 Wilcoxon 检验
    wt <- wilcox.test(
      Calinski_Harabasz ~ imp_method,
      data   = df_pair,
      exact  = FALSE )
    
    # 返回一行 tibble，列名即 method1_median 和 method2_median
    tibble(method1         = m_pair[1],
           method1_median  = method1_median,
           method2         = m_pair[2],
           method2_median  = method2_median,
           p_value         = wt$p.value
    )})


View(pairwise_results_seed_si)

write.table(as.data.frame(pairwise_results_seed_si),
            file = "seed_si_test.txt", sep = "\t",row.names = F)

# 使用示例
library(dplyr)
index_all_ms=rbind(index_all_sub,index_all_seed_sub)
index_all_ms_nn <- index_all_ms |>
  group_by(imp_method) |>
  mutate(silind_mean= median(silind, na.rm = TRUE)) |>
  mutate(CH_mean= median(Calinski_Harabasz, na.rm = TRUE)) |>
  ungroup()|>
  select(imp_method,silind_mean,CH_mean) |>
  unique()
index_all_ms_nn$silind_mean=round(index_all_ms_nn$silind_mean,2)
index_all_ms_nn$CH_mean=round(index_all_ms_nn$CH_mean,2)

index_all_ms_nn$minmax_silind=minmax_scale(index_all_ms_nn$silind_mean)

index_all_ms_nn$minmax_CH=minmax_scale(index_all_ms_nn$CH_mean)
index_all_ms_nn$method=c("MAI","SVD","RF","ori","MEDIAN","MEAN","kNN","HM","GCN")
index_all_ms_nn=index_all_ms_nn[,-1]
index_all_ms_nn=index_all_ms_nn[-4,]
index_all_ms_nn=index_all_ms_nn[,-c(1,2)]


library(funkyheatmap)

index_minmax=readRDS("D:/projects/SM_project/data/R_ana_rds/index_minmax.rds")
index_minmax$method=c("kNN","SVD","RF","MEAN", "MEDIAN" ,"MAI" , "HM"  ,"GCN")
index_minmax=index_minmax[,-c(2,4,6)]
index_minmax$minmax_NRMSE=1-index_minmax$minmax_NRMSE
index_minmax_all=index_minmax%>% inner_join(index_all_ms_nn,   
                                            by="method")


colnames(index_minmax_all)=c("Imputation_Methods",
                             "NRMSE","Pearson",
                             "Cosine","Silhouette","Calinski_Harabasz")
index_minmax_all_ranked <- index_minmax_all |>
  mutate(across(
    -1,
    ~ rank(-., ties.method = "min"),
    .names = "{.col}_rank"
  ))
#index_minmax_all_ranked$Numerical_Fidelity=c(3,2,1,5,6,7,7,4)
index_minmax_all_ranked$Numerical_Fidelity=c(6,7,8,4,3,2,2,5)
#index_minmax_all_ranked$Preservation_of_Spatial_Domain_Structure=c(7,3,1,8,6,3,5,2)
index_minmax_all_ranked$Preservation_of_Spatial_Domain_Structure=c(2,6,8,1,3,6,4,7)

index_minmax_all_ranked=index_minmax_all_ranked[,-c(7:11)]
index_minmax_all_f=index_minmax_all_ranked[,c(1,7,8,2,3,4,5,6)]
index_minmax_all_f=index_minmax_all_f[order(index_minmax_all_f$Preservation_of_Spatial_Domain_Structure, decreasing = F), ]

index_minmax_all_f_1=index_minmax_all_f[,c(1,4:8)]
index_minmax_all_f_1=t(index_minmax_all_f_1)
colnames(index_minmax_all_f_1)=index_minmax_all_f_1[1,]
index_minmax_all_f_1=index_minmax_all_f_1[-1,]
index_minmax_all_f_1=as.data.frame(index_minmax_all_f_1)
index_minmax_all_f_1$group <- c("Numerical_Fidelity", "Numerical_Fidelity", 
                                "Numerical_Fidelity",  "Spatial_Domain",
                                "Spatial_Domain")

library(tidyr)
library(dplyr)

saveRDS(index_minmax_all_f_1_long,
        file = "D:/projects/SM_project/data/R_ana_rds/index_minmax_all_f_1_long.rds")
index_minmax_all_f_1_long <- index_minmax_all_f_1 %>%
  rownames_to_column("metric") %>%   # 把行名变成一列 metric
  pivot_longer(
    cols = -c(metric, group),       # 除 metric 和 group 之外的列都转
    names_to = "Imputation_Methods",            # 新列：方法名（MEAN、kNN、...）
    values_to = "value"             # 新列：数值
  )
index_minmax_all_f_1_long$value=as.numeric(index_minmax_all_f_1_long$value)
index_minmax_all_f_1_long$metric <- factor(index_minmax_all_f_1_long$metric,
                                           levels = c("NRMSE" ,"Pearson" ,
                                                      "Cosine",
                                                      "Silhouette" ,
                                                      "Calinski_Harabasz"))
index_minmax_all_f_1_long$Imputation_Methods<- factor(index_minmax_all_f_1_long$Imputation_Methods,
                                           levels = c("MEAN" ,"kNN", 
                                                      "MEDIAN" ,"HM" ,"MAI" ,
                                                      "SVD"  ,
                                                      "GCN" , "RF" ))
library(ggnewscale)
red_palette  <- c("#FFFFFF", "#FBB4AE", "#FF2E4A", "#D1001C", "#67000D")
blue_palette <- c("#FFFFFF", "#9ECAE1", "#4292C6", "#08519C", "#08306B")

p1 <- ggplot(index_minmax_all_f_1_long,
            aes(x = metric, y = Imputation_Methods, size = value)) +
  # 第一类：Numerical_Fidelity，用自己的颜色渐变
  geom_point(
    data = ~ subset(.x, group == "Numerical_Fidelity"),
    aes(fill = value),
    shape = 21,            # 圆点，支持边框
    color = "black",       # 黑色边框
    stroke = 0.5,          # 边框宽度
    alpha = 1
  ) +
  scale_fill_gradientn(
    name = "Numerical Fidelity",
    colours = blue_palette
  ) +
  # 开一个新的颜色尺度（给第二类用）
  new_scale_fill() +
  # 第二类：Spatial_Domain，用另一套渐变
  geom_point(
    data = ~ subset(.x, group == "Spatial_Domain"),
    aes(fill  = value), 
    shape = 21,
    color = "black",
    stroke = 0.5,
    alpha = 1
  ) +
  scale_fill_gradientn(
    name = "Spatial Domain",
    colours = red_palette
  ) +
  # 大小刻度（所有点共享）
  scale_size(
    range = c(2, 12),
    breaks = c(0, 0.1, 0.25, 0.5, 0.75, 1),
    name = "Value"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "right"
  ) +
  labs(x = "Metric", y = "Imputation Method")
p1

# 绘制bar图
index_minmax_all_f_2=index_minmax_all_f[,c(1:3)]
df_long <- index_minmax_all_f_2 |>
  pivot_longer(
    cols = c(Numerical_Fidelity, `Preservation_of_Spatial_Domain_Structure`),
    names_to = "aspect",
    values_to = "rank"
  ) |> mutate(
    score = 9 - rank)
df_long$aspect <- factor(df_long$aspect,
                                     levels = c("Numerical_Fidelity", "Preservation_of_Spatial_Domain_Structure"))

df_long$Imputation_Methods <- factor(df_long$Imputation_Methods,levels = c("MEAN" ,"kNN", 
           "MEDIAN" ,"HM" ,"MAI" ,
           "SVD"  ,
           "GCN" , "RF" ))
saveRDS(df_long,
        file = "D:/projects/SM_project/data/R_ana_rds/index_minmax_all_f_2_long.rds")
p2 <- ggplot(df_long, aes(x = Imputation_Methods,
                          y = rank, fill = aspect)) +
  geom_col(width = 0.9) +
  scale_fill_manual(values = c("Numerical_Fidelity" = "#3F95D1",
                               "Preservation_of_Spatial_Domain_Structure" = "#DE5252"),
                    guide="none") +
  geom_text(aes(label = score),
            position = position_dodge(width = 0.7),
            hjust = -0.2, size = 4, color = "black") +
  facet_wrap(~ aspect, ncol = 2, scales = "free_y") +
  coord_flip() + 
  labs(x = "Imputation Method", y = "Rank (lower is better)",
       title = "Algorithm Ranks by Aspect") +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
library(aplot)
p2 + p1

ggplot(index_minmax_all_f_1_long, aes(
  x = metric,       # 横轴 = 指标（NRMSE, Pearsohttp://127.0.0.1:41145/graphics/plot_zoom_png?width=255&height=330n, Cosine...）
  y = Imputation_Methods,       # 纵轴 = 方法（MEAN, kNN, ...）
  size = value,     # 气泡大小 = 数值
  color = group     # 气泡颜色 = 分组
)) +
  geom_point(alpha = 0.8) +
  scale_size(range = c(2, 18),breaks = c(0,0.1,0.25 ,0.5,0.75, 1)) +   # 控制气泡大小范围
  scale_color_manual(values = c(
    "Numerical_Fidelity" = "steelblue",
    "Spatial_Domain" = "firebrick"
  )) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "right"
  ) +
  labs(
    x = "Metric",
    y = "Imputation Method",
    size = "Value",
    color = "Group"
  )


index_minmax_all_f$Numerical_Fidelity=1/index_minmax_all_f$Numerical_Fidelity
index_minmax_all_f$Preservation_of_Spatial_Domain_Structure=1/index_minmax_all_f$Preservation_of_Spatial_Domain_Structure
column_info=tibble(
  id=colnames(index_minmax_all_f),
  group=c(NA,"Overall","Overall","Numerical_Fidelity",
          "Numerical_Fidelity","Numerical_Fidelity",
          "Preservation_of_SD","Preservation_of_SD"),
  geom=c("text","bar","bar","circle","circle",
         "circle","circle","circle"),
  palette=c(NA,"palette_1","palette_2",
             "palette_1","palette_1","palette_1",
             "palette_2","palette_2"),
  legend = TRUE
)
column_info <- column_info |>
  mutate(
    options = case_when(
      geom == "text" ~ list(list(font_size = 10)),
      geom == "bar" ~ list(list(bar_width = 0.8)),
      geom == "circle" ~ list(list(border_color = NA)),
      TRUE ~ list(list())
    )
  )

library(grDevices)
library(RColorBrewer)
palettes <- list(
  palette_1 = brewer.pal(9, "Blues"),
  palette_2 = brewer.pal(9, "Reds")
)

index_minmax_all_f <- rbind(index_minmax_all_f, 
             data.frame(Imputation_Methods="circleSize",
                        Numerical_Fidelity=0, Preservation_of_Spatial_Domain_Structure=0, 
                        Pearson=0.4, Cosine=0.4, NRMSE=0.4, Silhouette=0.8, Calinski_Harabasz=1))
funky_heatmap(index_minmax_all_f,
              column_info = column_info,
              palettes=palettes)

####
index_all_seed_sub
rate=c(0.1,0.2,0.3,0.4,0.5,0.6)
metabolist_extract <- function(data,rate,metabolite) {
  data_1=data$results
  data_1_ori=data$data_c
  data_1_im=data$impute_list
  rate=rate
  test_locs_1=rownames(data_1[[1]][[1]]) %>% as.data.frame()
  split_columns <- strsplit(test_locs_1[,1], "_")
  test_locs_1 <- cbind(test_locs_1, 
                       data.frame(t(sapply(split_columns, unlist))))
  test_locs_1=test_locs_1[,-1]
  test_locs_1[] <- lapply(test_locs_1, function(x) substr(x, 2, nchar(x)))
  test_locs_1=lapply(test_locs_1,as.numeric) %>% as.data.frame()
  colnames(test_locs_1)=c("sdimx","sdimy")
  list_all=list()
  for (i in 1:length(rate)){
    data_rate=data_1[[i]]
    list_a=list()
    for (j in 1:7){
      if(j != 6){
        impm=data_1_im[j]
        data_imp=data_rate[[j]] %>% as.data.frame()
        metabolite_list=data_imp[,metabolite]
        metabolist_allinfo=data.frame(value=metabolite_list)
        metabolist_allinfo=cbind(metabolist_allinfo,test_locs_1)
        list_a[[j]] <- list(res = metabolist_allinfo,
                            method = impm, 
                            data_rate = data_rate)
      }
      else{
        impm=data_1_im[j]
        data_imp=data_rate[[j]] %>% as.data.frame()
        colnames(data_imp)=colnames(as.data.frame(data_rate[[5]]))
        metabolite_list=data_imp[,metabolite]
        metabolist_allinfo=data.frame(value=metabolite_list)
        metabolist_allinfo=cbind(metabolist_allinfo,test_locs_1)
      }
      list_a[[j]] <- list(res = metabolist_allinfo,
                          method = impm, 
                          data_rate = rate[i])
    }
    list_all[[i]]=list(list_a)
  }
  return(list_all)}



dataset1_M2=metabolist_extract(MCAR_dataset2,rate,"C45H78NO7PNa")
dataset1_M2_0.3=dataset1_M2[[3]][[1]]

data_1_0.3_gcn=read.table("D:/projects/SM_project/result/dataset1_rate0.3.txt",
                          header = T,sep = '\t')

data_1_0.3_dropout=read.table("D:/projects/SM_project/data/dropout_Data/testdata_1_dropout_0.3.txt",
                            header = T,sep = '\t')
visualization=data_1_0.3_dropout[,c("x","y","C42H82NO8PK")]
visualization=data_1_0.3_gcn[,c("x","y","C42H82NO8PK")]
metabolite=data_1_0.3_$C42H82NO8PK
visualization=data.frame(x=test_locs_1$sdimx,
                         y=test_locs_1$sdimy,
                         C42H82NO8PK=metabolite)

p=ggplot(visualization, aes(x =x, y = y, 
                             color =C42H82NO8PK)) +
  geom_point(size = 1.5, alpha = 1,
             shape =15)   +
  scale_color_gradientn(colours = c("#2656db",
                                    "#476edc", 
                                    "#FFFFFF",
                                    "#db5952",
                                    "#D73027"),
                        values= rescale(c(min(visualization$C42H82NO8PK,
                                              na.rm=TRUE),
                                          median(visualization$C42H82NO8PK, na.rm=TRUE),
                                          max(visualization$C42H82NO8PK, na.rm=TRUE) )),
                        guide   = "colourbar" )+
  labs(title = paste(""),
       x = "", y = "", 
       color = "Intensity") + 
  theme_void()+
  theme(legend.text= element_text(size = 20),
      legend.title = element_text(size = 20),
      panel.grid.major = element_blank(),        
      panel.grid.minor = element_blank(),
      legend.key.size = unit(0.9, 'cm'),
      panel.background = element_rect(fill = "white",
                                      colour = NA),
      plot.background  = element_rect(fill = "white", 
                                      colour = NA),
      plot.margin = margin( l = 0.5,unit = "pt"),
      legend.box.margin   = margin( r = 15 ,unit = "pt"),
      legend.margin       = margin( r = 3, unit = "pt"))
p
ggsave(filename ="data_1_0.3_svd.tiff",
       plot =p,width = 11, height =6.5,
       dpi  = 300,compression = "lzw")



data_2_0.3_gcn=read.table("D:/projects/SM_project/result/imputation_result/dataset4_rate0.3.txt",
                          header = T,sep = '\t')

data_2_0.3_dropout=read.table("D:/projects/SM_project/data/dropout_Data/testdata_4_dropout_0.3.txt",
                              header = T,sep = '\t')
data_2_ori=read.table("D:/projects/SM_project/data/dropout_Data/testdata_4_ori.txt",
                              header = T,sep = '\t')
visualization=data_2_0.3_dropout[,c("x","y","C10H11NONa")]
visualization=data_2_0.3_gcn[,c("x","y","C10H11NONa")]
metabolite=data_2_ori$C10H11NONa

visualization=data.frame(x=data_2_0.3_gcn$x,
                         y=data_2_0.3_gcn$y,
                         C10H11NONa=metabolite)
p=ggplot(visualization,
         aes(x =x, y = y, color =C10H11NONa)) +
  geom_point(size = 1.5, alpha = 1,
             shape =15)   +
  scale_color_gradientn(colours = c("#2656db",
                                    "#476edc", 
                                    "#FFFFFF",
                                    "#db5952",
                                    "#D73027"),
                        values= rescale(c(min(visualization$C10H11NONa,
                                              na.rm=TRUE),
                                          median(visualization$C10H11NONa, 
                                                 na.rm=TRUE),
                                          max(visualization$C10H11NONa,
                                              na.rm=TRUE) )),
                        guide   = "colourbar" )+
  labs(title = paste(""),
       x = "", y = "", 
       color = "Intensity") + 
  theme_void()+
  theme(legend.text= element_text(size = 20),
        legend.title = element_text(size = 20),
        panel.grid.major = element_blank(),        
        panel.grid.minor = element_blank(),
        legend.key.size = unit(0.9, 'cm'),
        panel.background = element_rect(fill = "white",
                                        colour = NA),
        plot.background  = element_rect(fill = "white", 
                                        colour = NA),
        plot.margin = margin( l = 1,unit = "pt"),
        legend.box.margin   = margin( r = 15 ,unit = "pt"),
        legend.margin       = margin( r = 3, unit = "pt"))
p
ggsave(filename ="data_2_0.3_gcn.tiff",
       plot =p,width = 4.3, height =4.8,
       dpi  = 300,compression = "lzw")


dataset2_M1=metabolist_extract(MCAR_dataset4,rate,"C10H11NONa")
dataset1_M2_0.3=dataset2_M1[[3]][[1]]
data_2_0.3_knn=dataset1_M2_0.3[[1]]$res
data_2_0.3_svd=dataset1_M2_0.3[[2]]$res
data_2_0.3_rf=dataset1_M2_0.3[[3]]$res
data_2_0.3_mean=dataset1_M2_0.3[[4]]$res
data_2_0.3_median=dataset1_M2_0.3[[5]]$res
data_2_0.3_mai=dataset1_M2_0.3[[6]]$res
data_2_0.3_hm=dataset1_M2_0.3[[7]]$res
value=data_2_0.3_svd$value
p=ggplot(data_2_0.3_svd,
         aes(x =sdimx, y = sdimy, color =value)) +
  geom_point(size = 1.5, alpha = 1,
             shape =15)   +
  scale_color_gradientn(colours = c("#2656db",
                                    "#476edc", 
                                    "#FFFFFF",
                                    "#db5952",
                                    "#D73027"),
                        values= rescale(c(min(value,
                                              na.rm=TRUE),
                                          median(value, 
                                                 na.rm=TRUE),
                                          max(value,
                                              na.rm=TRUE) )),
                        guide   = "colourbar" )+
  labs(title = paste(""),
       x = "", y = "", 
       color = "Intensity") + 
  theme_void()+
  theme(legend.text= element_text(size = 20),
        legend.title = element_text(size = 20),
        panel.grid.major = element_blank(),        
        panel.grid.minor = element_blank(),
        legend.key.size = unit(0.9, 'cm'),
        panel.background = element_rect(fill = "white",
                                        colour = NA),
        plot.background  = element_rect(fill = "white", 
                                        colour = NA),
        plot.margin = margin( l = 1,unit = "pt"),
        legend.box.margin   = margin( r = 15 ,unit = "pt"),
        legend.margin       = margin( r = 3, unit = "pt"))
p
ggsave(filename ="data_2_0.3_svd.tiff",
       plot =p,width = 4.3, height =4.8,
       dpi  = 300,compression = "lzw")
#####
setwd("D:/projects/SM_project/data/RData/")
load("0712.RData")
####spot ggplots####
df_pct <- testdata_list_pro_cal %>%
  count(proportion_category, name = "n") %>%
  mutate(prop = n / sum(n))
library(scales) 
# 2) 用 geom_col() 画高度为 prop 的柱
df_pct$prop_2=paste0(round(df_pct$prop,2)*100,"%")
c=df_pct$proportion_category
df_pct$proportion_category <- factor(df_pct$proportion_category,
                                    levels = c)
my_colors=c("#e1f5fe","#b3e5fc","#81d4fa","#4fc3f7",
            "#29b6f6","#03a9f4","#039be5","#0288d1",
            "#0277bd","#01579b","#034a82")
p=ggplot(df_pct, aes(x = proportion_category, y = n,
                   fill = proportion_category)) +
  geom_col( width = 0.6 ) +
  geom_text(
    aes(label = n, y = n),
    vjust   = -0.4,      # 往柱顶上方挪一点
    size    = 8,
    colour = "black" ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = "",
       title ="Distribution of metabolites by proportion of missing values" ) +
  scale_fill_manual(
      values = my_colors,
      guide  = guide_legend(title = "Proportion") )+
  theme_minimal() +
  theme(axis.line.x         = element_line(color = "black"),
        axis.line          = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.x = element_blank(),
        axis.title.y  = element_blank(),
        axis.text.y   = element_blank(),
        axis.ticks.y  = element_blank(),
        axis.line.y   = element_blank(),
        axis.text.x  = element_text(angle = 45, hjust = 1,
                                    size = 20,
                                      colour = "black"),
        axis.title.x  = element_text(size = 20),
        legend.text= element_text(size = 20),
        legend.title = element_text(size = 20),
        plot.title = element_text(size = 24,  face = "bold", 
                                  hjust = 0.5 ),
        legend.key.size = unit(0.9, 'cm'),
        panel.background = element_rect(fill = "white",
                                        colour = NA),
        plot.background  = element_rect(fill = "white", 
                                        colour = NA),
        plot.margin = margin( l = 1,unit = "pt"),
        legend.box.margin   = margin( r = 15 ,unit = "pt"),
        legend.margin       = margin( r = 3, unit = "pt"))
p
ggsave(filename ="allmetabolite_bar_num.pdf",
       plot =p,width = 12, height =8,
       dpi  = 300)


p_pie=ggplot(df_pct, aes(x = "", y = prop, 
                         fill = proportion_category)) +
  geom_col(width = 1,  color = "white",
           position = "fill") +
  geom_text(aes(label =paste0(round(prop * 100, 1), "%")),
            position = position_fill(vjust = 0.6),fontface = "bold",  
            size     = 8, colour  =  "darkgray")+
  coord_polar(theta = "y", start = 0, direction = -1) +
  scale_fill_manual(values =my_colors)  +
  theme_void() +
  theme(legend.position = "right",
        text = element_text(size =17),
        axis.text =element_blank(),
        legend.text= element_text(size = 20),
        legend.title = element_text(size = 20),
        plot.title = element_text(size = 24,  face = "bold", 
                                  hjust = 0.5 ),
        legend.key.size = unit(0.9, 'cm'),
        panel.background = element_rect(fill = "white",
                                        colour = NA),
        plot.background  = element_rect(fill = "white", 
                                        colour = NA),
        plot.margin = margin( l = 1,unit = "pt"),
        legend.box.margin   = margin( r = 15 ,unit = "pt"),
        legend.margin       = margin( r = 3, unit = "pt"))
p_pie
setwd("D:/projects/SM_project/figures/0623/")
ggsave(filename ="allmetabolite_bar_pie.pdf",
       plot =p_pie,width =8, height =7,
       dpi  = 300)

library(ggplot2)
library(dplyr)

# 构造示例数据：19个数据集，每个数据集有50到200个点
set.seed(42)

s_nums_f=c(17809,16804,19249,3665,3856,3355,7163,8188,
           7421,5052,15651,89507,87239,64690,
           1535,2082,2332,4212,4839)
m_nums_f=c(40,74,71,43,39,46,58,80
           ,66,72,90,33,37,40,32,39,36,34,42)

setwd("D:/projects/MS/metaspace/test_data/test_Dataset/dataset_fdr10/")
setwd("D:/projects/SM_project/data/metaspace_Data/")

setwd("D:/projects/SM_project/data/dropout_Data/updated_Data/")
ori_files <- list.files(
  path       = "D:/projects/SM_project/data/dropout_Data/updated_Data/",
  pattern    = "ori",         
  full.names = F,        
  recursive  = FALSE         
)
file_list=list.files()
file_list=file_list[-1]
file_nrow_1=list()
for (i in seq_along(file_list)) {
  data <- read.table(file_list[i],
                     sep = ',',
                     header =T,
                     row.names = "mol_formula")
  data=data[,-c(1:4)]
  metabolite_n=nrow(data)
  spot_n=ncol(data)
  x1=data.frame(dataset=paste0("testdata",i+6),
                metabolite_n=metabolite_n,
                spot_n=spot_n)
  file_nrow_1=rbind(file_nrow_1,x1)
}

file_nrow_2=list()
for (i in seq_along(ori_files)) {
  data <- read.table(ori_files[i],
                     sep = '\t',
                     header =T)
  metabolite_n=nrow(data)
  spot_n=ncol(data)
  x1=data.frame(dataset=paste0("testdata",i+14),
                metabolite_n_fil=metabolite_n,
                spot_n_fil=spot_n)
  file_nrow_2=rbind(file_nrow_2,x1)
}
file_nrow_1$s_nums_f=s_nums_f
file_nrow_1$s_nums_r=file_nrow_1$spot_n-file_nrow_1$s_nums_f
file_nrow_1$m_nums_f=m_nums_f
file_nrow_1$m_nums_r=file_nrow_1$metabolite_n-file_nrow_1$m_nums_f
file_nrow_1$s_f_porp=round(file_nrow_1$s_nums_f/file_nrow_1$spot_n,2)
file_nrow_1$s_r_porp=round(file_nrow_1$s_nums_r/file_nrow_1$spot_n,2)
file_nrow_1$m_f_porp=round(file_nrow_1$m_nums_f/file_nrow_1$metabolite_n,2)
file_nrow_1$m_r_porp=round(file_nrow_1$m_nums_r/file_nrow_1$metabolite_n,2)

dataset_class=c("dataset_1_1","dataset_1_2","dataset_1_3",
                "dataset_2_1","dataset_2_2","dataset_2_3",
                "dataset_3_1","dataset_3_2","dataset_3_3",
                "dataset_3_4","dataset_3_5",
                "dataset_4_1","dataset_4_2","dataset_4_3",
                "dataset_5_1","dataset_5_2","dataset_5_3",
                "dataset_5_4","dataset_5_5")
file_nrow_1$dataset_class=dataset_class
library(dplyr)
library(tidyr)
s_porp=file_nrow_1[,c(12,8,9)]
m_porp=file_nrow_1[,c(12,10,11)]
s_porp$dataset_class <- factor(s_porp$dataset_class,
                               levels = dataset_class)
m_porp$dataset_class <- factor(m_porp$dataset_class,
                               levels = dataset_class)
s_porp_long <- s_porp %>%
  pivot_longer(
    cols = c(s_f_porp, s_r_porp), names_to = "s_porp",
    values_to = "porp"
  )
m_porp_long <- m_porp %>%
  pivot_longer(
    cols = c(m_f_porp, m_r_porp), names_to = "m_porp",
    values_to = "porp_2"
  )

p1=ggplot(s_porp_long,
          aes(x    = dataset_class,     
              y    = porp,
              fill = s_porp)) +
  geom_col(width = 0.7, color = "white") +  
  geom_text(aes(label = porp), 
            vjust = 0.8,size = 5) +
  scale_fill_manual(values =c("#F7C8DC","#C7CEFC")) +      
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line.x     = element_blank(),
    axis.ticks.x    = element_blank(),
    axis.line.y     = element_blank(),
    axis.ticks.y    = element_blank(),
    axis.title.x = element_blank(),
    axis.text.y     = element_blank(),
    axis.title.y    = element_blank(),
    panel.border    = element_blank(),
    legend.position    = "right",
    text                = element_text(size = 17),
    axis.text.x         = element_text(size = 17, 
                                       angle = 45,
                                       hjust = 1),
    legend.key.size     = unit(0.9, 'cm'),
    axis.title.x.top    = element_text(size = 17)
  ) 
p2=ggplot(m_porp_long,
          aes(x    = dataset_class,     
              y    = porp_2,
              fill = m_porp)) +
  geom_col(width = 0.7, color = "white") +  
  geom_text(aes(label = porp_2), 
            vjust = 0.8,size = 5) +
  scale_fill_manual(values =c("#F7C8DC","#C7CEFC")) +      
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line.x     = element_blank(),
    axis.ticks.x    = element_blank(),
    axis.line.y     = element_blank(),
    axis.ticks.y    = element_blank(),
    axis.text.y     = element_blank(),
    axis.title.y    = element_blank(),
    axis.title.x    = element_blank(),
    panel.border    = element_blank(),
    legend.position    = "right",
    text                = element_text(size = 17),
    axis.text.x         =  element_blank(),
    legend.key.size     = unit(0.9, 'cm'),
    axis.title.x.top    = element_text(size = 17)
  ) 
p2
library(patchwork)
p_f=p1/p2
p_f
ggsave(filename = "D:/projects/SM_project/figures/0623/porp.svg",
       plot =p_f,width =13, height =12)
data_nums<- data.frame(s_nums=s_nums_f,
                       m_nums=m_nums_f,
                       dataset=dataset_class,
                       data=dataset_class)
data_nums
data_nums <- data_nums[order(-data_nums$s_nums), ]
data_nums$dataset <- factor(data_nums$dataset ,
                            levels = data_nums$dataset)
data_nums$data <- factor(data_nums$data ,
                         levels = dataset_class)
#angle = 30, hjust = 0.1,vjust = -0.5,
custom_colors <- c("dataset_1_1"="#FFF9C4",
                   "dataset_1_2"="#FFEB3B",
                   "dataset_1_3"="#FBC02D",
                   "dataset_2_1"= "#E1BEE7",
                   "dataset_2_2"= "#BA68C8",
                   "dataset_2_3"= "#7B1FA2",
                   "dataset_3_1"= "#FFE4EC",
                   "dataset_3_2"= "#FFB6C1",
                   "dataset_3_3"= "#FF8FAB",
                   "dataset_3_4"= "#F06292",
                   "dataset_3_5"= "#C2185B",
                   "dataset_4_1" = "#C8E6C9",
                   "dataset_4_2" = "#81C784",
                   "dataset_4_3" = "#388E3C",
                   "dataset_5_1"= "#E0F7FA",
                   "dataset_5_2"= "#B3E5FC",
                   "dataset_5_3"= "#4FC3F7",
                   "dataset_5_4"= "#0288D1",
                   "dataset_5_5"= "#01579B")
p1=ggplot(data_nums, aes(x = dataset,
                         y = s_nums, fill = data)) +
  geom_col(width = 0.6, color = "white", linewidth = 0.8) +
  geom_text(aes(label =  s_nums), size = 5,
            vjust=-0.3) +
  labs(x = "", y = "Spot number",
       title = "")  +
  scale_fill_manual(values = custom_colors)+
  theme_minimal(base_size = 15)+
  theme(axis.text.x = element_text(angle = 45,
                                   hjust = 1),
        axis.text.y = element_blank(),
        text = element_text(size =13.5),
        legend.key.size = unit(0.7, 'cm'),
        axis.text = element_text(size = 13),
        legend.text= element_text(size = 10),
        panel.grid.major.x = element_blank())
#angle = 320,hjust = 0.2, vjust =0.9
p2=ggplot(data_nums, aes(x = dataset,
                         y = m_nums, fill = data)) +
  geom_col(width = 0.6, color = "white", linewidth = 0.8) +
  geom_text(aes(label =m_nums), size = 5,
            vjust=1.3) +
  labs(x = "", y = "Metabolites number",
       title = "")  +
  scale_fill_manual(values = custom_colors)+
  scale_y_reverse(expand = expansion(mult = c(0.1, 0))) + 
  theme_minimal(base_size = 15)+
  theme(axis.text.x = element_blank(),
        axis.text.y = element_blank(),
        text = element_text(size =13.5),
        legend.position = "none",
        axis.text = element_text(size = 13),
        legend.text= element_text(size = 10),
        panel.grid.major.x = element_blank())
p2
library(patchwork)
p_f=p1/p2
ggsave(filename = "D:/projects/SM_project/figures/0623/Metabolite_bar.svg",
       plot =p_f,width =13, height =12)
###
df_prop <- testdata_list_pro_cal%>%
  # 先按 dataset 和 proportion_category 计数
  count(dataset, proportion_category, name = "count") %>%
  # 再按 dataset 计算占比
  group_by(dataset) %>%
  mutate(
    prop = count / sum(count)
  ) %>%
  ungroup()
df_wide <- df_prop %>%
  select(-count) %>% 
  pivot_wider(
    names_from  = proportion_category,
    values_from = prop
  )
df_wide[is.na(df_wide)] <- 0
df_wide<-df_wide[order(as.numeric(sub("^dataset", "", df_wide$dataset))),]
df_wide$dataset_class=dataset_class
df_wide=df_wide[,c(2:13)]
df_long <- df_wide %>%
  pivot_longer(
    cols       = 1:11,                  
    names_to   = "proportion_category", 
    values_to  = "zero_porp"            
  )
df_long$zero_porp=round(df_long$zero_porp,2)
df_long <- df_long %>%  filter(zero_porp > 0)   
ggplot(df_long, aes(x = "", y = zero_porp, fill = proportion_category)) +
  geom_col(width = 1) +                      # 等于 geom_bar(stat="identity", position="stack")
  coord_polar(theta = "y", start = 0) +
  facet_wrap(~ dataset_class) +
  theme_void()  
ggplot(df_long, aes(x = "", y = zero_porp, fill = proportion_category)) +
  geom_col(width = 1, color = "white") +     # color="white" 只是分割线
  coord_polar(theta = "y", start = 0) +
  facet_wrap(~ dataset_class) +
  scale_fill_manual(values = custom_colors, na.value = NA) +
  theme_void() +
  theme(legend.position = "right")
custom_colors <- c( "#FFE4EC", "#FFB6C1", "#FF8FAB", "#F06292",
                    "#C2185B",
                    "#E0F7FA","#B3E5FC", "#4FC3F7", 
                    "#0288D1","#01579B",
                    "#FFF5CC")

p_pie=ggplot(df_long, aes(x = factor(1), y = zero_porp, fill = proportion_category)) +
  geom_col(width = 1, position = "fill", color = "white") +
  geom_text(aes(label = ifelse(zero_porp > 0.1, 
                               paste0(round(zero_porp * 100, 1), "%"), "" )),
            position = position_fill(vjust = 0.5),fontface = "bold",  
            size     = 4, colour  =  "darkgray")+
  coord_polar(theta = "y", start = 0) +
  facet_wrap(~ dataset_class) +
  scale_fill_manual(values =custom_colors)  +
  theme(legend.position = "right"
        ,text = element_text(size =17),
        axis.text = element_text(size = 17),
        legend.key.size = unit(0.9, 'cm'),
        axis.title.x.top= element_text(size = 17),
        axis.text.x.bottom = element_text(size = 17))+
  theme_void() 
ggsave(filename = "D:/projects/SM_project/figures/0623/p_pie.svg",
       plot =p_pie,width =11, height =9)
####gc cluster####
#07 width = 11, height =9 res 0.2 0.5
#06 width = 6.7 + 0.2, height =6 res 0.2 0.6
#05 width = 6, height =8 res 0.3 0.5
setwd("D:/projects/SM_project/data/cluster_Data/")
gc_06_rf  <- readRDS("gc_06_rf.rds")
gc_05_rf  <- readRDS("gc_05_rf.rds")
gc_07_rf  <- readRDS("gc_07_rf.rds")

gc_06_gcn=read.table(file = "gc_06_r8_gcn.txt",
                          header = T,sep = "\t")
gc_06_ori=read.table(file = "gc_06_r8_withspot.txt",
                          header = T,sep = "\t")
gc_05_rf=cbind(gc_05_gcn[,1:2],gc_05_rf)
gc_06_rf=cbind(gc_06_gcn[,1:2],gc_06_rf)
gc_07_rf=cbind(gc_07_gcn[,1:2],gc_07_rf)

seobj_gc_05_ori=ReadSM_mtx(gc_05_ori)
seobj_gc_05_gcn  =ReadSM_mtx(gc_05_gcn)
seobj_gc_05_rf  =ReadSM_mtx(gc_05_rf)
seobj_gc_06_ori=ReadSM_mtx(gc_06_ori)
seobj_gc_06_gcn  =ReadSM_mtx(gc_06_gcn)
seobj_gc_06_rf  =ReadSM_mtx(gc_06_rf)

seobj_gc_07_rf  =ReadSM_mtx(gc_07_rf)
seobj_gc_07_gcn  =ReadSM_mtx(gc_07_gcn)
seobj_gc_07_ori  =ReadSM_mtx(gc_07_ori)
all_vars <- ls(pattern = "^seobj_gc_07_")
methods <- sub(".*_(.+)$", "\\1", all_vars )

custom_colors <- c( "#F27794","#C7CEFC","#CDB4DB", "#635B3A",
                    "#FFF5CC","#ADA795","#6A98F1","#B8396B",  
                    "#EBBED3", "#FBDECC",  "#8C4F66",
                    "#85A7BA", "#A7C1E2", "#F7C8DC" ,"#EBEBEB",
                    "#659BBB","#ECC9A8",  "#DBE8F8","#E0D9D7",
                    "#3F3824","#76BAE0" ,"#AA9EB6")
setwd("D:/projects/SM_project/result/gc_cluster/")
res=c(0.2,0.6,0.7)
res=c(0.7)
for (num in 1:length(all_vars)){
  meth=methods[num]
  var=all_vars[num]
  data=get(var)
  for(r in 1:length(res)){
    re=res[r]
    for (a in 1:1){
      combined.data <- NormalizeData(data,
                                     verbose = FALSE)
      combined.data <- FindVariableFeatures(combined.data, 
                                            verbose = FALSE)
      combined.data <- ScaleData(combined.data, 
                                 verbose = FALSE)
      combined.data <- RunPCA(combined.data, npcs = 10,
                              reduction.name = "spt.pca",
                              verbose = FALSE)
      combined.data <- FindNeighbors(combined.data, dims = 1:10, 
                                     reduction = "spt.pca",
                                     verbose = FALSE)
      combined.data <- RunUMAP(combined.data, dims = 1:10, 
                               reduction = "spt.pca", 
                               reduction.name = "spt.umap", 
                               verbose = FALSE)
      combined.data <- FindClusters(combined.data, 
                                    resolution = re, 
                                    cluster.name = "ST_clusters",
                                    algorithm=a,
                                    verbose = FALSE)
      md=data.frame(x=combined.data@meta.data$x_coord,
                    y=combined.data@meta.data$y_coord,
                    Cluster=combined.data@meta.data$ST_clusters) 
      color_palette <- colorRampPalette(custom_colors)(length(unique(md$Cluster)))
      p=ggplot(md, 
               aes(x = as.numeric(x),
                   y = as.numeric(y),
                   color = Cluster)) +
        geom_point(size = 1.5, alpha = 1,
                   shape =15) +  
        theme_minimal() +                  
        labs(title = "", x = "", y = "") + 
        scale_color_manual(values = color_palette)+
        theme(panel.grid.major.x = element_blank(),
              panel.grid.minor.y = element_blank(),
              panel.grid.major.y = element_blank(),
              panel.grid.minor.x = element_blank(),
              axis.text.x   = element_blank(),
              axis.text.y   = element_blank(),
              legend.key.size = unit(1.2, 'cm'),
              panel.background = element_rect(fill = "white", colour = NA),
              plot.background  = element_rect(fill = "white", colour = NA),
              legend.text= element_text(size = 22),
              legend.title = element_text(size = 23))+
        guides(color = guide_legend(override.aes = list(size = 10),
                                    ncol = 2))
      filename=paste0("gc_07_",meth,"_","algo","_",a,"_","res_",re,".tiff")
      ggsave(filename =filename, plot =p,
             dpi  = 300,compression = "lzw",  
             width = 11.3, height =9)
    }
  }
}

