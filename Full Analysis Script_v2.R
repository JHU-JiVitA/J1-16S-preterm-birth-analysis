library(ggplot2)

path=getwd()
load(file.path(path,"Dataset","vami_VMB_ptb.RData"))

###Figure 1C. Molecular-BV transitions from early to late pregnancy

library(ggsankey)
library(ggplot2)

##Sankey 
analytic_dataset_for_sankey=subset(analytic_dataset,Early_BV!="Not recorded" & Late_BV!="Not recorded")
for_sankey=make_long(analytic_dataset_for_sankey,c("Early_BV","Late_BV"))
n_id=length(unique(analytic_dataset_for_sankey$id));n_id
for_sankey$node=factor(for_sankey$node,levels=c("No Molecular BV (CST I-III,V)","Molecular BV (CST IV A-C)"))
for_sankey$next_node=factor(for_sankey$next_node,levels=c("No Molecular BV (CST I-III,V)","Molecular BV (CST IV A-C)"))

##Generate Plot
ggplot(for_sankey, aes(x = x, next_x = next_x,node = node,next_node = next_node,fill = node,color=node)) +
  geom_alluvial(node.alpha=1,flow.alpha=0.4,node.lwd=.75,width = .25,color="black") + 
  # theme_sankey(base_size = 16)+
  scale_fill_manual("Molecular BV",values=c("Molecular BV (CST IV A-C)"="#e01d1a","No Molecular BV (CST I-III,V)"="#2f73af"))+
  scale_x_discrete(labels=c("Early_BV"="Early Pregnancy","Late_BV"="Late Pregnancy"))+
  scale_y_continuous(breaks = n_id*seq(0,1,.2),label = scales::percent_format(scale = 100 / n_id))+
  # geom_alluvial_label(size = 3.5, color = 1, fill = "white") +
  xlab("Pregnancy Visit")+
  ylab("Percent of Women")+
  ggtitle("Molecular BV (early - late pregnancy)")+
  theme(legend.position = "right")+
  annotate("text",x = 1,y=n_id*.4,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Early_BV)[2]/n_id*100))+
  annotate("text",x = 1,y=n_id*.9,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Early_BV)[3]/n_id*100))+
  annotate("text",x = 2,y=n_id*.4,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Late_BV)[2]/n_id*100))+
  annotate("text",x = 2,y=n_id*.9,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Late_BV)[3]/n_id*100))

##Supplemental Figure 2 Molecular-BV transitions from early to late pregnancy including those who are missing data at one pregnancy timepoint

analytic_dataset_for_sankey=subset(analytic_dataset,!is.na(Early_BV) | !is.na(Late_BV))
for_sankey=make_long(analytic_dataset_for_sankey,c("Early_BV","Late_BV"))
n_id=length(unique(analytic_dataset_for_sankey$id));n_id
for_sankey$node=factor(for_sankey$node,levels=c("Not recorded","No Molecular BV (CST I-III,V)","Molecular BV (CST IV A-C)"))
for_sankey$next_node=factor(for_sankey$next_node,levels=c("Not recorded","No Molecular BV (CST I-III,V)","Molecular BV (CST IV A-C)"))

ggplot(for_sankey, aes(x = x, next_x = next_x,node = node,next_node = next_node,fill = node,color=node)) +
  geom_alluvial(node.alpha=1,flow.alpha=0.4,node.lwd=.75,width = .25,color="black") + 
  # theme_sankey(base_size = 16)+
  scale_fill_manual("Molecular BV",values=c("Not recorded"='#46a449',"Molecular BV (CST IV A-C)"="#e01d1a","No Molecular BV (CST I-III,V)"="#2f73af"))+
  scale_x_discrete(labels=c("Early_BV"="Early Pregnancy","Late_BV"="Late Pregnancy"))+
  scale_y_continuous(breaks = n_id*seq(0,1,.2),label = scales::percent_format(scale = 100 / n_id))+
  # geom_alluvial_label(size = 3.5, color = 1, fill = "white") +
  xlab("Pregnancy Visit")+
  ylab("Percent of Women")+
  ggtitle("Molecular BV (early - late pregnancy)")+
  theme(legend.position = "right")+
  annotate("text",x = 1,y=n_id*.9,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Early_BV)[3]/n_id*100))+
  annotate("text",x = 1,y=n_id*.5,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Early_BV)[2]/n_id*100))+
  annotate("text",x = 1,y=n_id*.1,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Early_BV)[1]/n_id*100))+
  annotate("text",x = 2,y=n_id*.9,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Late_BV)[3]/n_id*100))+
  annotate("text",x = 2,y=n_id*.5,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Late_BV)[2]/n_id*100))+
  annotate("text",x = 2,y=n_id*.1,label=sprintf('%.1f',table(analytic_dataset_for_sankey$Late_BV)[1]/n_id*100))

##Supplemental Figure 3 and 4  ---------------------------------------------------

###Subset data for Supplemental Figures 3 and 4
barchart.data=subset(analytic_dataset,
                     !is.na(CST) & 
                       !is.na(preterm)
                     )

#Create factor Variables in the desired order for the plot
barchart.data$subCST=factor(barchart.data$subCST,
                            levels=c("I-A","I-B","II","III-A","III-B","V","IV-A","IV-B","IV-C0","IV-C1","IV-C2","IV-C3","IV-C4")
                            )
barchart.data$NugentCat3=factor(barchart.data$NugentCat3,
                                levels=c("High","Inter.","Low")
                                )

#Store CST in a vector for the bottom sub x-axis labels
cst.labs=c("I","II","III","V","IV-A","IV-B","IV-C")

##Supplemental Figure 3: Stacked bar chart of specimen frequencies by sub-CST and Nugent score classified as high (7-10), intermediate (4-7) or low (0-3).

#Store sub CSTs in a vector for the bottom x-axis labels
subcst.labs=c("I-A","I-B","II","III-A","III-B","V","IV-A","IV-B","IV-C0","IV-C1","IV-C2","IV-C3","IV-C4")

##Store sub CST frequencies in a vector for the (Exclude records where Nugent Score is missing (n=6))
subcst.counts=table(
  barchart.data$subCST[which(!is.na(barchart.data$NugentCat3))]
  )
subcst.counts=subcst.counts[subcst.labs]

#Remove sub CSTS "II","V","IV-A","IV-B" from bottom x-axis labels so they only appear in bottom sub x-axis labels
subcst.labs[which(subcst.labs %in% c("II","V","IV-A","IV-B"))]=""

##Drop counts and labels for the sub CSTs with zero counts (IV-C2)
subcst.counts2=subcst.counts[subcst.counts>0]
subcst.labs2=subcst.labs[subcst.counts>0]

#Store percentage of Lactobacillus dominant or not Lactobacillus dominant specimens in a vector for the top x-axis label
#Exclude records where Nugent Score is missing (n=6))
perc=paste0("(",
            sprintf('%.1f',
                prop.table(
                          table(barchart.data$Lacto_dom[which(!is.na(barchart.data$NugentCat3))])
                           )*100
                ),
            "%)"
            )

#Generate plot
ggplot(data=subset(barchart.data, !is.na(subCST) & !is.na(NugentCat3)))+geom_bar(aes(fill=NugentCat3, group=NugentCat3, x=subCST),width=.75,position="fill",stat="count")+scale_fill_manual("",values=c("High"="#e5615e","Inter."="#daeeee","Low"="#5ba3e3"))+theme_minimal()+theme(panel.grid.major.x = element_blank(),panel.grid.minor.y=element_blank(),panel.grid.major.y = element_line(colour = "black",linewidth = 1),axis.title.y=element_text(size=20),legend.position = "right",axis.text.x=element_blank())+
  scale_y_continuous(breaks = seq(0,1,.2))+
  annotate("text", x = 3, y =  1.05,label = paste0("italic(Lactobacillus)~'dominated'~'", perc[1], "'"),parse = TRUE)+
  annotate("text", x = 10, y =  1.05,label = paste0("'Not'~italic(Lactobacillus)~'dominated'~'", perc[2], "'"),parse=T)+
  annotate("text", x = (1:length(subcst.labs2)), y = 1.02,label = as.numeric(subcst.counts2))+
  annotate("text", x = 1:length(subcst.labs2), y = - .02,label = subcst.labs2)+
  annotate("text", c(1.5, 3,4.5,6,7,8,10.5), y = - 0.065, label =cst.labs)+
  ylab("Prop. sample in nugent cat.")+
  xlab("subCST")+
  geom_segment(x=c(2.5),xend=c(2.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(3.5),xend=c(3.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(5.5),xend=c(5.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(6.5),xend=c(6.5),y=-.02,yend=1.02,linewidth=1)+
  geom_segment(x=c(7.5),xend=c(7.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(8.5),xend=c(8.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(.5),xend=c(.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(12.5),xend=c(12.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(.5),xend=c(12.5),y=1,yend=1,linewidth=1)+
  geom_segment(x=c(.5),xend=c(12.5),y=0,yend=0,linewidth=1)+ 
  # annotate("text", c(1.5, 3,4.5,6,7,8,11), y = - 0.065, label=subcst.labs)+
  ylab("Prop. sample in nugent cat.")


# Supplemental Figure 4: Stacked bar chart of specimen frequencies by sub-CST and vaginal pH 

#Store sub CSTs in a vector for the bottom x-axis labels
subcst.labs=c("I-A","I-B","II","III-A","III-B","V","IV-A","IV-B","IV-C0","IV-C1","IV-C2","IV-C3","IV-C4")

##Store sub CST frequencies in a vector for the (Exclude records where Nugent Score is missing (n=6))
subcst.counts=table(
  barchart.data$subCST[which(!is.na(barchart.data$NugentCat3))]
  )
subcst.counts=subcst.counts[subcst.labs]

#Remove sub CSTS "II","V","IV-A","IV-B" from bottom x-axis labels so they only appear in bottom sub x-axis labels
subcst.labs[which(subcst.labs %in% c("II","V","IV-A","IV-B"))]=""

##Drop counts and labels for the sub CSTs with zero counts (IV-C2)
subcst.counts2=subcst.counts[subcst.counts>0]
subcst.labs2=subcst.labs[subcst.counts>0]

#Store percentage of Lactobacillus dominant or not Lactobacillus dominant specimens in a vector for the top x-axis label
#Exclude records where Nugent Score is missing (n=6))
perc=paste0("(",
            sprintf('%.1f',
                    prop.table(
                      table(barchart.data$Lacto_dom[which(!is.na(barchart.data$NugentCat3))])
                      )*100
                    ),
            "%)"
            )

#Generat plot

ggplot(data=subset(barchart.data, !is.na(subCST) & !is.na(pHCat)))+geom_bar(aes(fill=pHCat, group=pHCat, x=subCST),width=.75,position="fill",stat="count",show.legend = T)+scale_fill_manual("",values=c("\u22655.5"="#36a84f","5.0-5.5"="#d7f499","4.5-5.0"="#f7ef6d","\u22644.5"="#f59a43"),labels=c("\u22655.5"="\u22655.5","5.0-5.5"="5.0-5.5","4.5-5.0"="4.5-5.0","\u22644.5"="\u22644.5"),drop=F)+theme_minimal()+theme(panel.grid.major.x = element_blank(),panel.grid.minor.y=element_blank(),panel.grid.major.y = element_line(colour = "black",linewidth = 1),axis.title.y=element_text(size=20),legend.position = "right",axis.text.x=element_blank())+
  scale_y_continuous(breaks = seq(0,1,.2))+
  annotate("text", x = 3, y =  1.05,label =   paste0("italic(Lactobacillus)~'dominated'~'", perc[1], "'"),parse = TRUE)+
  annotate("text", x = 10, y =  1.05,label = paste0("'Not'~italic(Lactobacillus)~'dominated'~'", perc[2], "'"),parse=T)+
  annotate("text", x = (1:length(subcst.labs2)), y = 1.02,label = as.numeric(subcst.counts2))+
  annotate("text", x = 1:length(subcst.labs2), y = - .02,label = subcst.labs2)+
  annotate("text", c(1.5, 3,4.5,6,7,8,10.5), y = - 0.065, label =cst.labs)+
  xlab("subCST")+
  geom_segment(x=c(2.5),xend=c(2.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(3.5),xend=c(3.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(5.5),xend=c(5.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(6.5),xend=c(6.5),y=-.02,yend=1.02,linewidth=1)+
  geom_segment(x=c(7.5),xend=c(7.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(8.5),xend=c(8.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(.5),xend=c(.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(12.5),xend=c(12.5),y=0,yend=1,linewidth=1)+
  geom_segment(x=c(.5),xend=c(12.5),y=1,yend=1,linewidth=1)+
  geom_segment(x=c(.5),xend=c(12.5),y=0,yend=0,linewidth=1)+ 
  # annotate("text", c(1.5, 3,4.5,6,7,8,11), y = - 0.065, label=subcst.labs)+
  ylab("Prop. sample in pH cat.")



##Load Table 1 Function
source(file.path(path,"Functions/table_one_function_share_v2.rds"))


# Table 1. Baseline characteristics of Participants included in Study --------

###Some women (n=570) had both Early and Late Pregnancy Visits
table(duplicated(analytic_dataset$id),analytic_dataset$visit)

##Drop the second visit for these women to generate the table
analytic_dataset_table=analytic_dataset[duplicated(analytic_dataset$id)==F,]

numeric_vars=c("ga_bv_visit_wk_e","ga_bv_visit_wk_l")
all_vars=c("trt","ga_bv_visit_wk_e","ga_bv_visit_wk_l",'agecat3_18','vemagecat4',"parity4","prevStillMiss2","shortPregInterval2","bmicat3",'semuac_med_cat','ssreligion',"edu3",'ssreadw2','lsi2','sspaidw2','sstoilet2','tobaccat3','alccat3','vesoap_bath','m3anc_3','bvstatus_cat2','bvevertrt_42')

##Generate table

table_1=table_one(
  d=analytic_dataset_table,
  group="preterm",
  uid="id",
  numeric_vars=numeric_vars, 
  all_vars=all_vars,
  include_pvalues=T,
  include_total_sample=T,
  count_missing=F,
  split_binary_vars=T,
  digits = 1,
  seed = 1234
)
#NOTE: P-value results may vary from run to run for those variables where Fisher' Exact p-values were generated by simulation 

##Retain and order the table columns I wish to keep
table_1=table_1[,c("Variable",grep(paste0(c("Overall",levels(analytic_dataset_table$preterm)),collapse="|"),names(table_1),value = T),"p-value")]
##Keep only the mean(sd) summary statistics for continuous variables
table_1=table_1[-grep("median",table_1$Variable,value=F,fixed=F),]
View(table_1)


# Suppl. Table 2: Participant characteristics by vaginal microbiota community state type in early pregnancy --------

###Some women (n=570) had both Early and Late Pregnancy Visits
table(duplicated(analytic_dataset$id),analytic_dataset$visit)

##Drop the second visit for these women to generate the table
analytic_dataset_table=analytic_dataset[duplicated(analytic_dataset$id)==F,]

##Subset the Early pregnancy records
analytic_dataset_table=subset(analytic_dataset_table,visit=="Early pregnancy")

numeric_vars=c("ga_bv_visit_wk_e","ga_bv_visit_wk_l")
all_vars=c("trt","ga_bv_visit_wk_e","ga_bv_visit_wk_l",'agecat3_18','vemagecat4',"parity4","prevStillMiss2","shortPregInterval2","bmicat3",'semuac_med_cat','ssreligion',"edu3",'ssreadw2','lsi2','sspaidw2','sstoilet2','tobaccat3','alccat3','vesoap_bath','m3anc_3','bvstatus_cat2','bvevertrt_42')

table_s2=table_one(
  d=analytic_dataset_table,
  group="CST2",
  uid="id",
  numeric_vars=numeric_vars, 
  all_vars=all_vars,
  include_pvalues=T,
  include_total_sample=T,
  count_missing=F,
  split_binary_vars=T,
  digits = 1,
  seed = 1234
)
#NOTE: P-value results may vary from run to run for those variables where Fisher' Exact p-values were generated by simulation 

##Retain and order the table columns I wish to keep
table_s2=table_s2[,c("Variable",grep(paste0(c("Overall",levels(analytic_dataset_table$CST2)),collapse="|"),names(table_s2),value = T),"p-value")]
##Keep only the mean(sd) summary statistics for continuous variables
table_s2=table_s2[-grep("median",table_s2$Variable,value=F,fixed=F),]
View(table_s2)

# Suppl. Table 5. Community state types by term and late, moderate, and very preterm birth--------

##Early Pregnancy
##Subset the Early pregnancy records
analytic_dataset_table=subset(analytic_dataset,visit=="Early pregnancy")

#Code  term and late, moderate, and very preterm birth as a factor variable
analytic_dataset_table$pretermAll2=analytic_dataset_table$pretermAll
analytic_dataset_table$pretermAll2=factor(analytic_dataset_table$pretermAll2,levels=c(0,1,2,3),labels=c('Term','Late PTB 34-<37','Mod PTB 32-<34','Very PTB 28-<32'))
table(analytic_dataset_table$pretermAll2,analytic_dataset_table$pretermAll,useNA = "ifany")
label(analytic_dataset_table$pretermAll2)="Preterm"

numeric_vars=NULL
all_vars=c("CST2")

#Generate tables
table_s5_early=table_one(
  d=analytic_dataset_table,
  group="pretermAll2",
  uid="id",
  numeric_vars=numeric_vars, 
  all_vars=all_vars,
  include_pvalues=T,
  include_total_sample=T,
  count_missing=F,
  split_binary_vars=T,
  digits = 1,
  seed = 1234
)
#NOTE: P-value results may vary from run to run for those variables where Fisher' Exact p-values were generated by simulation 

##Retain and order the table columns I wish to keep
table_s5_early=table_s5_early[,c("Variable",grep(paste0(c("Overall",levels(analytic_dataset_table$pretermAll2)),collapse="|"),names(table_s5_early),value = T),"p-value")]
View(table_s5_early)


##Late Pregnancy
##Subset the Early pregnancy records
analytic_dataset_table=subset(analytic_dataset,visit=="Late pregnancy")

#Code  term and late, moderate, and very preterm birth as a factor variable
analytic_dataset_table$pretermAll2=analytic_dataset_table$pretermAll
analytic_dataset_table$pretermAll2=factor(analytic_dataset_table$pretermAll2,levels=c(0,1,2,3),labels=c('Term','Late PTB 34-<37','Mod PTB 32-<34','Very PTB 28-<32'))
table(analytic_dataset_table$pretermAll2,analytic_dataset_table$pretermAll,useNA = "ifany")
label(analytic_dataset_table$pretermAll2)="Preterm"

numeric_vars=NULL
all_vars=c("CST2")

table_s5_late=table_one(
  d=analytic_dataset_table,
  group="pretermAll2",
  uid="id",
  numeric_vars=numeric_vars, 
  all_vars=all_vars,
  include_pvalues=T,
  include_total_sample=T,
  count_missing=F,
  split_binary_vars=T,
  digits = 1,
  seed = 1234
)
#NOTE: P-value results may vary from run to run for those variables where Fisher' Exact p-values were generated by simulation 

##Retain and order the table columns I wish to keep
table_s5_late=table_s5_late[,c("Variable",grep(paste0(c("Overall",levels(analytic_dataset_table$pretermAll2)),collapse="|"),names(table_s5_late),value = T),"p-value")]
View(table_s5_late)

# Table 2. Characteristics of the vaginal microbiota in early and late pregnancy--------

numeric.vars=c("shannon","inv.simpson","richness","even")
all.vars=c("total.patients","CST2","subcst3",numeric.vars)

table.2=data.frame()

set.seed(308)
for (num in c(((levels(analytic_dataset$visit))))){
  
  for(v in all.vars){
    sub.pop=num
    
    if(v!="total.patients"){
      
      if(!v %in% numeric.vars){
        table.2[v,"Variable"]=as.character(label(analytic_dataset)[v])
        table.2[v,"Variable Used"]=v
        
        Ns=table(analytic_dataset[which(analytic_dataset$visit %in% sub.pop),v],useNA = "ifany")
        
        if(eval(parse(text=paste("is.ordered(analytic_dataset$",v,") | is.factor(analytic_dataset$",v,")",sep="")))){
          for (i in eval(parse(text=paste("unique(levels(analytic_dataset$",v,"))",sep="")))){
            table.2[paste(v,":",i),"Variable"]=i
            table.2[paste(v,":",i),num]=paste(Ns[i],"(",sprintf('%.2f',prop.table(Ns)[i]*100),"%)",sep="")
            if(i==levels(analytic_dataset[,v])[1]) table.2[paste(v,":",i),"p-value"]=fisher.test(table(analytic_dataset[,v],analytic_dataset[,"visit"]),simulate.p.value = T)$p.value
          }
        } else  {
          table.2[v,"Variable"]=as.character(label(analytic_dataset)[v])
          table.2[v,"Variable Used"]=v
          table.2[paste(v,": Yes"),"Variable"]="Yes"
          table.2[paste(v,": Yes"),num]=paste(Ns["1"],"(",sprintf('%.2f',prop.table(Ns)["1"]*100),"%)",sep="")
          if(i=="0") table.2[paste(v,": Yes"),"p-value"]=fisher.test(table(analytic_dataset[,v],analytic_dataset[,"visit"]),simulate.p.value = T)$p.value
          if(!v %in% numeric.vars) {rm(Ns)}
        }
        table.2[paste(v,": missing"),"Variable"]="Missing"
      }
      else if(v %in% numeric.vars){
        medians=median(analytic_dataset[which(analytic_dataset$visit %in% sub.pop),v],na.rm=T);#names(medians)=numeric.vars
        iqr=quantile(analytic_dataset[which(analytic_dataset$visit %in% sub.pop),v],probs=c(0.25,0.75),na.rm=T)#;names(iqr)=numeric.vars
        ranges=range(analytic_dataset[which(analytic_dataset$visit %in% sub.pop),v],na.rm=T)#;names(iqr)=numeric.vars
        
        table.2[v,"Variable"]=as.character(label(analytic_dataset)[v])
        table.2[v,"Variable Used"]=v
        table.2[paste(v," : ","median[Q1,Q3]",sep=""),"Variable"]="median[Q1,Q3]"
        table.2[paste(v," : ","median[Q1,Q3]",sep=""),num]=paste(sprintf('%.2f',medians),"[",sprintf('%.2f',iqr[1]),",",sprintf('%.2f',iqr[2]),"]",sep="") 
        table.2[paste(v," : ","median[Q1,Q3]",sep=""),"p-value"]=kruskal.test(analytic_dataset[,v]~analytic_dataset[,"visit"])$p.value
        
        table.2[paste(v," : ","median[min,max]",sep=""),"Variable"]="median[min,max]"
        table.2[paste(v," : ","median[min,max]",sep=""),num]=paste(sprintf('%.2f',medians),"[",sprintf('%.2f',abs(ranges[1])),",",sprintf('%.2f',ranges[2]),"]",sep="")
        rm(medians,iqr,ranges)
      }
      table.2[paste(v,": missing"),"Variable"]="Missing"
      table.2[paste(v," : ","missing",sep=""), num]=ifelse(v %in% c("cd4_count.cat","VL.cat","art_current"), summary(analytic_dataset[which(analytic_dataset$hiv_current %in% "Positive" & analytic_dataset$visit %in% sub.pop),v])["NA's"],summary(analytic_dataset[which(analytic_dataset$visit %in% sub.pop),v])["NA's"])
    } else if(v=='total.patients'){
      table.2['Total Patients',"Variable"]="N"
      Ns=length(unique(analytic_dataset$id[analytic_dataset$visit %in% sub.pop]))
      table.2['Total Patients',num]=Ns
      rm(Ns)
    }
  }
}
table.2=table.2[,c("Variable","Early pregnancy", "Late pregnancy" ,"p-value","Variable Used")]
View(table.2)
table.2$`p-value`=sprintf('%.3f',table.2$`p-value`)
table.2$`p-value`[table.2$`p-value`<0.001]="<0.001"
table.2$`p-value`[table.2$`p-value` %in% "NA"]=NA
table.2=table.2[,c("Variable","Early pregnancy", "Late pregnancy" ,"p-value")]
colnames(table.2)=c("Variable","Early pregnancy", "Late pregnancy","p-value")
rownames(table.2)=1:nrow(table.2)
View(table.2)
table.2=table.2[which(table.2$Variable!="Missing"),]

# Table 3. Community State Type Associations with Preterm Birth -----------

##CSTs: III, IV vs I,II,V (referent)

library(glmtoolbox)

#Define model covariates
numeric.vars=c("ga_bv_visit_wk")
exposure="CST2"
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
all.vars=union(exposure,covars)

#Run models and Generate table
source(file.path(path,"Functions/extract_gee_results_by_subset.rds"))
table.3=extract_gee_results_by_subset(
  dataset = analytic_dataset,
  outcome= "preterm2",
  cluster_id = "sectorid",
  all.vars = all.vars,
  exposure = exposure,
  numeric.vars = numeric.vars,
  subset_var = "visit",
  subgroups = c("Early pregnancy", "Late pregnancy")
)
View(table.3)



##CSTs: III-A, III-B, IV vs I,II,V (referent)
analytic_dataset$CST3=as.character(analytic_dataset$CST)
analytic_dataset$CST3[which(analytic_dataset$subCST=="III-A")]="III-A"
analytic_dataset$CST3[which(analytic_dataset$subCST=="III-B")]="III-B"
analytic_dataset$CST3[which(analytic_dataset$CST3 %in% c("IV-A","IV-B","IV-C" ))]="IV"
analytic_dataset$CST3[which(analytic_dataset$CST3 %in% c("I","II","V" ))]="I,II,V"
table(analytic_dataset$CST3,analytic_dataset$subCST)
analytic_dataset$CST3=factor(analytic_dataset$CST3,levels=c("I,II,V","III-A","III-B","IV"))
label(analytic_dataset$CST3)="Community State Type"

#Define model covariates
numeric.vars=c("ga_bv_visit_wk")
exposure="CST3"
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
all.vars=union(exposure,covars)

source(file.path(path,"Functions/extract_gee_results_by_subset.rds"))
table.3=extract_gee_results_by_subset(
  dataset = analytic_dataset,
  outcome= "preterm2",
  cluster_id = "sectorid",
  all.vars = all.vars,
  exposure = exposure,
  numeric.vars = numeric.vars,
  subset_var = "visit",
  subgroups = c("Early pregnancy", "Late pregnancy")
)
View(table.3)


###CST transitions vs Persistent in CST I, II or V (referent)
library(glmtoolbox)
exposure="transition_cat"
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
numeric.vars=c("age","ga_bv_visit_wk")
all.vars=union(exposure,covars)

glm.data=na.omit(subset(analytic_dataset,select=which(names(analytic_dataset) %in% c(all.vars,"visit","preterm2","sectorid",v))))

source(file.path(path,"Functions/extract_gee_results_by_subset.rds"))
multivariable.table=extract_gee_results_by_subset(
  dataset = glm.data,
  outcome= "preterm2",
  cluster_id = "sectorid",
  all.vars = all.vars,
  exposure = exposure,
  numeric.vars = numeric.vars,
  subset_var = "visit",
  subgroups = c("Early pregnancy")
)
View(multivariable.table)

# Suppl. Table 6. Sub-Community State Type associations with Preterm Birth --------

library(glmtoolbox)
##Code a CSTs to separate III-A , III-B, I-A,II,V and I-B
analytic_dataset$CST4=as.character(analytic_dataset$CST)
analytic_dataset$CST4[which(analytic_dataset$subCST=="III-A")]="III-A"
analytic_dataset$CST4[which(analytic_dataset$subCST=="III-B")]="III-B"
analytic_dataset$CST4[which(analytic_dataset$CST4 %in% c("IV-A","IV-B","IV-C" ))]="IV"
analytic_dataset$CST4[which(analytic_dataset$subCST %in% c("I-A","II","V" ))]="I-A,II,V"
analytic_dataset$CST4[which(analytic_dataset$subCST %in% c("I-B"))]="I-B"
table(analytic_dataset$CST4,analytic_dataset$subCST)
analytic_dataset$CST4=factor(analytic_dataset$CST4,levels=c("I-A,II,V","I-B","III-A","III-B","IV"))
label(analytic_dataset$CST4)="Community State Type"

numeric.vars=c("ga_bv_visit_wk")
exposure="CST4"
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
all.vars=union(exposure,covars)


source(file.path(path,"Functions/extract_gee_results_by_subset.rds"))
table.3=extract_gee_results_by_subset(
  dataset = analytic_dataset,
  outcome= "preterm2",
  cluster_id = "sectorid",
  all.vars = all.vars,
  exposure = exposure,
  numeric.vars = numeric.vars,
  subset_var = "visit",
  subgroups = c("Early pregnancy", "Late pregnancy")
)
View(table.3)


# Suppl. Table 7: Taxa associated with preterm birth using multivariable log-binomial regression fitted by GEE (Model including all taxa identified by elastic net) --------
taxa=names(analytic_dataset)[c(49:167)]

##Remove Genera with Zero Counts
drop=names(which(apply(analytic_dataset[,taxa],2,sum)==0))
analytic_dataset=subset(analytic_dataset,select=c(which(!names(analytic_dataset) %in% drop)))
rm(drop)

##Remove Genera with Zero Variance
drop=names(which(apply(analytic_dataset[,taxa],2,var)==0))
analytic_dataset=subset(analytic_dataset,select=c(which(!names(analytic_dataset) %in% drop)))
rm(drop)

##Separate out early and late specimens and those with no VMB data
j7_early=subset(analytic_dataset,visit=="Early pregnancy")
j7_late=subset(analytic_dataset,visit=="Late pregnancy")

###Remove taxa in with studywide mean <10^-4
drop=names(which(apply(j7_early[,taxa],2,mean)<1e-4));drop
j7_early=subset(j7_early,select=c(which(!names(j7_early) %in% drop)))
rm(drop)

drop=names(which(apply(j7_late[,taxa],2,mean)<1e-4));drop
j7_late=subset(j7_late,select=c(which(!names(j7_late) %in% drop)))
rm(drop)

##Early Pregnancy
##Penalized Regression with relative abundances
library(glmnet)
j7_early=subset(j7_early,!is.na(preterm2))
comm=j7_early[,names(j7_early) %in% taxa]
comm=comm[complete.cases(comm),]
names(comm)

stand=T
set.seed(12345)
enet=cv.glmnet(x=as.matrix(comm),y=j7_early$preterm2,alpha=0.5,standardize=stand,family="binomial")
opt.lambda=enet$lambda.min
enet=glmnet(x=as.matrix(comm),y=j7_early$preterm2,lambda=opt.lambda,alpha=0.5,standardize=stand,family="binomial")
selected.early=rownames(coef(enet))[which(coef(enet)!=0)][-1];selected.early

comm2=comm
comm2[,selected.early]=apply(as.matrix(comm2[,selected.early]),2,function(x){if(fivenum(x)[2]>0) {cut(x,breaks=fivenum(x),include.lowest=T,right=F,labels=F)} else if(fivenum(x)[4]>0) {as.numeric(cut2(x,cuts=fivenum(x)[c(4)]))} else {ifelse(x>0,1,0)}})
##Code selected taxa into levels depending on their distributions:
##quartiles when sufficient variability allowed meaningful distribution-based cut-points; 
##≥ third quartile when lower quantiles were zero; 
##present versus absent for more sparse taxa. 
for(i in selected.early){
  if(all(c(1,2,3,4) %in% unique(comm2[,i]))){
    comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("<Q1","Q1-Q2","Q2-Q3",">Q3"))
  } 
  else if(all(c(1,2) %in% unique(comm2[,i]))){comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("<Q3","\u2265Q3"))
  } 
  else if(all(c(0,1) %in% unique(comm2[,i]))){comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("Absent","Present"))
  }
}
str(comm2[,selected.early])

#Fit Adjusted 'Debiased' Models
library(glmtoolbox)

exposure=selected.early
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
all.vars=union(exposure,covars)
glm.data=cbind(j7_early$preterm2,subset(j7_early,select=c("sectorid",covars)),comm2)
names(glm.data)[1]="preterm2"
eqn=paste("preterm2~",paste(paste(exposure,collapse="+"),paste(covars,collapse='+'),sep ="+"))
early.adjusted.model=try(glmgee(as.formula(eqn),data=glm.data,id=glm.data$sectorid,family=poisson(link='log'),corstr='Exchangeable',maxit=1000))
summary(early.adjusted.model)

###Tabulate Adjusted Early Model
source(file.path(path,"Functions/extract_multiple_gee_model_results2.rds"))
# Extract and tabulate results
multivariable.table.early <- extract_multiple_gee_results(
    model.data      = glm.data,
    outcome         = "preterm2",
    cluster_id      = "sectorid",
    exposure        = exposure,
    numeric.vars    = numeric.vars,
    covars          = covars,
    p_adjust_method = "holm",
    table_prefix    = "Early"
  )

names(multivariable.table.early) <- c("Variable", "Early : N", 
                                        "Early : aRR(95%CI)", 
                                        "Early : pvalue",
                                        "index")

View(multivariable.table.early)

##Late
##Penalized Regression with relative abundances
library(glmnet)
j7_late=subset(j7_late,!is.na(preterm2))
comm=j7_late[,names(j7_late) %in% taxa]
comm=comm[complete.cases(comm),]
View(comm)

stand=T
set.seed(12345)
enet=cv.glmnet(x=as.matrix(comm),y=j7_late$preterm2,alpha=0.5,standardize=stand,family="binomial")
opt.lambda=enet$lambda.min
enet=glmnet(x=as.matrix(comm),y=j7_late$preterm2,lambda=opt.lambda,alpha=0.5,standardize=stand,family="binomial")
selected.late=rownames(coef(enet))[which(coef(enet)!=0)][-1];selected.late

comm2=comm
comm2[,selected.late]=apply(as.matrix(comm2[,selected.late]),2,function(x){if(fivenum(x)[2]>0) {cut(x,breaks=fivenum(x),include.lowest=T,right=F,labels=F)} else if(fivenum(x)[4]>0) {as.numeric(cut2(x,cuts=fivenum(x)[c(4)]))} else {ifelse(x>0,1,0)}})
##Code selected taxa into levels depending on their distributions:
##quartiles when sufficient variability allowed meaningful distribution-based cut-points; 
##≥ third quartile when lower quantiles were zero; 
##present versus absent for more sparse taxa. 
for(i in selected.late){
  if(all(c(1,2,3,4) %in% unique(comm2[,i]))){
    comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("<Q1","Q1-Q2","Q2-Q3",">Q3"))
  } 
  else if(all(c(1,2) %in% unique(comm2[,i]))){comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("<Q3","\u2265Q3"))
  } 
  else if(all(c(0,1) %in% unique(comm2[,i]))){comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("Absent","Present"))
  }
}
str(comm2[,selected.late])

#Fit Adjusted' Debiased' Model
exposure=selected.late
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
all.vars=union(exposure,covars)
glm.data=cbind(j7_late$preterm2,subset(j7_late,select=c("sectorid",covars)),comm2)
names(glm.data)[1]="preterm2"
eqn=paste("preterm2~",paste(paste(exposure,collapse="+"),paste(covars,collapse='+'),sep ="+"))
late.adjusted.model=try(glmgee(as.formula(eqn),data=glm.data,id=glm.data$sectorid,family=poisson(link='log'),corstr='Exchangeable',maxit=1000))
summary(late.adjusted.model)

###Tabulate Adjusted Late Model
source(file.path(path,"Functions/extract_multiple_gee_model_results2.rds"))
# Extract and tabulate results
multivariable.table.late <- extract_multiple_gee_results(
  model.data      = glm.data,
  outcome         = "preterm2",
  cluster_id      = "sectorid",
  exposure        = exposure,
  numeric.vars    = numeric.vars,
  covars          = covars,
  p_adjust_method = "holm",
  table_prefix    = "Late"
)

View(multivariable.table.late)

##Merge Early and Late Tables
multivariable.table.merged=merge(multivariable.table.early,multivariable.table.late,all=T)
multivariable.table.merged=multivariable.table.merged[order(multivariable.table.merged$index),]
rownames(multivariable.table.merged)=1:nrow(multivariable.table.merged)
multivariable.table.merged=subset(multivariable.table.merged,select=-c(index))
View(multivariable.table.merged)


# Suppl. Table 8. Sensitivity analysis based on analyses from Suppl. Table 7. --------

###Early
j7_early=subset(j7_early,!is.na(preterm2))
comm=j7_early[,names(j7_early) %in% taxa]
comm=comm[complete.cases(comm),]
names(comm)
comm2=comm
##Code selected taxa into levels depending on their distributions:
##quartiles when sufficient variability allowed meaningful distribution-based cut-points; 
##≥ third quartile when lower quantiles were zero; 
##present versus absent for more sparse taxa. 
comm2[,selected.early]=apply(as.matrix(comm2[,selected.early]),2,function(x){if(fivenum(x)[2]>0) {cut(x,breaks=fivenum(x),include.lowest=T,right=F)} else if(fivenum(x)[4]>0) {as.numeric(cut2(x,cuts=fivenum(x)[c(4)]))} else {ifelse(x>0,1,0)}})
for(i in selected.early){
  if(all(c(1,2,3,4) %in% unique(comm2[,i]))){
    comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("<Q1","Q1-Q2","Q2-Q3",">Q3"))
    } 
  else if(all(c(1,2) %in% unique(comm2[,i]))){
    comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("<Q3","\u2265Q3"))
    } 
  else if(all(c(0,1) %in% unique(comm2[,i]))){comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("Absent","Present"))
  }
}
str(comm2[,selected.early])

#Adjusted
exposure=selected.early
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
all.vars=union(exposure,covars)
numeric.vars=c("ga_bv_visit_wk")

model.list=list(c("m3anc_3","shortPregInterval2","vesoap_bath"),c("shortPregInterval2"))
glm.data=cbind(j7_early$preterm2,subset(j7_early,select=c("sectorid",covars,unique(unlist(model.list)))),comm2)
names(glm.data)[1]="preterm2"


###Tabulate Early Sensitivity Analysis Models
source(file.path(path,"Functions/extract_multiple_gee_model_results2.rds"))
sensitivity.results_early <- extract_multiple_gee_results(
  model.data      = glm.data,
  outcome         = "preterm2",
  cluster_id      = "sectorid",
  exposure        = exposure,
  numeric.vars    = numeric.vars,
  covars          = covars,
  model.list      = model.list,
  table_prefix    = "Early",
  p_adjust_method = "holm"
)

View(sensitivity.results_early)


###Late
j7_late=subset(j7_late,!is.na(preterm2))
comm=j7_late[,names(j7_late) %in% taxa]
comm=comm[complete.cases(comm),]
names(comm)
comm2=comm
##Code selected taxa into levels depending on their distributions:
##quartiles when sufficient variability allowed meaningful distribution-based cut-points; 
##≥ third quartile when lower quantiles were zero; 
##present versus absent for more sparse taxa. 
comm2[,selected.late]=apply(as.matrix(comm2[,selected.late]),2,function(x){if(fivenum(x)[2]>0) {cut(x,breaks=fivenum(x),include.lowest=T,right=F)} else if(fivenum(x)[4]>0) {as.numeric(cut2(x,cuts=fivenum(x)[c(4)]))} else {ifelse(x>0,1,0)}})
for(i in selected.late){
  if(all(c(1,2,3,4) %in% unique(comm2[,i]))){
    comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("<Q1","Q1-Q2","Q2-Q3",">Q3"))
  } 
  else if(all(c(1,2) %in% unique(comm2[,i]))){
    comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("<Q3","\u2265Q3"))
  } 
  else if(all(c(0,1) %in% unique(comm2[,i]))){comm2[,i]=factor(comm2[,i],levels=sort(unique(comm2[,i])),labels=c("Absent","Present"))
  }
}
str(comm2[,selected.late])

#Adjusted
exposure=selected.late
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
all.vars=union(exposure,covars)
numeric.vars=c("ga_bv_visit_wk")

model.list=list(c("m3anc_3","shortPregInterval2","vesoap_bath"),c("shortPregInterval2"))
glm.data=cbind(j7_late$preterm2,subset(j7_late,select=c("sectorid",covars,unique(unlist(model.list)))),comm2)
names(glm.data)[1]="preterm2"


###Tabulate Late Sensitivity Analysis Models
source(file.path(path,"Functions/extract_multiple_gee_model_results2.rds"))
sensitivity.results_late <- extract_multiple_gee_results(
  model.data      = glm.data,
  outcome         = "preterm2",
  cluster_id      = "sectorid",
  exposure        = exposure,
  numeric.vars    = numeric.vars,
  covars          = covars,
  model.list      = model.list,
  table_prefix    = "Late",
  p_adjust_method = "holm"
)

View(sensitivity.results_late)

###Merge Early and Late
sensitivity.results.merged=merge(sensitivity.results_early,sensitivity.results_late,all=T)
sensitivity.results.merged=sensitivity.results.merged[order(sensitivity.results.merged$Model,sensitivity.results.merged$index),]
rownames(sensitivity.results.merged)=1:nrow(sensitivity.results.merged)
sensitivity.results.merged=subset(sensitivity.results.merged,select=-c(Model,index))
View(sensitivity.results.merged)


# Suppl. Table 9: Associations between Lactobacillus crispatus and Lactobacillus iners groups and preterm birth using multivariable log-binomial regression fitted by GEE --------

##L. crispatus and L. iners assessed separately

## Early Pregnancy

##Subset out early pregnancy with VMB data
j7_early=subset(analytic_dataset,visit=="Early pregnancy" & !is.na(CST))
j7_early=subset(j7_early,!is.na(preterm2))

##Specify a prior taxa to test
selected.early=c("Lactobacillus_crispatus", "Lactobacillus_iners")
j7_early2=j7_early
##Code selected taxa into levels depending on their distributions:
##quartiles when sufficient variability allowed meaningful distribution-based cut-points; 
##≥ third quartile when lower quantiles were zero; 
##present versus absent for more sparse taxa. 

j7_early2[,selected.early]=apply(as.matrix(j7_early2[,selected.early]),2,function(x){if(fivenum(x)[2]>0) {as.numeric(cut(x,breaks=fivenum(x),include.lowest=T,right=F))} else if(fivenum(x)[4]>0) {as.numeric(cut2(x,cuts=fivenum(x)[c(4)]))} else {ifelse(x>0,1,0)}})
for(i in selected.early){
  if(all(c(1,2,3,4) %in% unique(j7_early2[,i]))){
    j7_early2[,i]=factor(j7_early2[,i],levels=sort(unique(j7_early2[,i])),labels=c("<Q1","Q1-Q2","Q2-Q3",">Q3"))
  } 
  else if(all(c(1,2) %in% unique(j7_early2[,i]))){
      j7_early2[,i]=factor(j7_early2[,i],levels=sort(unique(j7_early2[,i])),labels=c("<Q3","\u2265Q3"))
  } 
  else if(all(c(0,1) %in% unique(j7_early2[,i]))){
        j7_early2[,i]=factor(j7_early2[,i],levels=sort(unique(j7_early2[,i])),labels=c("Absent","Present"))}
  }
str(j7_early2[,selected.early])

library(glmtoolbox)

exposure=selected.early
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
numeric.vars=c("age","ga_bv_visit_wk")

#label exposure variables
label(j7_early2$Lactobacillus_crispatus)="L. crispatus"
label(j7_early2$Lactobacillus_iners)="L. iners"

source(file.path(path,"Functions/extract_gee_results_by_subset.rds"))

table.s9_early=data.frame()
for(v in exposure){
  
  all.vars=union(v,covars)
  
  model_table=extract_gee_results_by_subset(
    dataset = j7_early2,
    outcome= "preterm2",
    cluster_id = "sectorid",
    all.vars = all.vars,
    exposure = v,
    numeric.vars = numeric.vars,
    subset_var = "visit",
    subgroups = "Early pregnancy")
  model_table[1,1]=label(j7_early2[,v])
  model_table$index=paste0(v," : ", 0:length(levels(j7_early2[,v])))
  table.s9_early=rbind(table.s9_early,model_table)
}
View(table.s9_early)

## Late Pregnancy

##Subset out late pregnancy with VMB data
j7_late=subset(analytic_dataset,visit=="Late pregnancy" & !is.na(CST))
j7_late=subset(j7_late,!is.na(preterm2))

##Specify a prior taxa to test
selected.late=c("Lactobacillus_crispatus", "Lactobacillus_iners")
j7_late2=j7_late
##Code selected taxa into levels depending on their distributions:
##quartiles when sufficient variability allowed meaningful distribution-based cut-points; 
##≥ third quartile when lower quantiles were zero; 
##present versus absent for more sparse taxa. 

j7_late2[,selected.late]=apply(as.matrix(j7_late2[,selected.late]),2,function(x){if(fivenum(x)[2]>0) {as.numeric(cut(x,breaks=fivenum(x),include.lowest=T,right=F))} else if(fivenum(x)[4]>0) {as.numeric(cut2(x,cuts=fivenum(x)[c(4)]))} else {ifelse(x>0,1,0)}})
for(i in selected.late){
  if(all(c(1,2,3,4) %in% unique(j7_late2[,i]))){
    j7_late2[,i]=factor(j7_late2[,i],levels=sort(unique(j7_late2[,i])),labels=c("<Q1","Q1-Q2","Q2-Q3",">Q3"))
  } 
  else if(all(c(1,2) %in% unique(j7_late2[,i]))){
    j7_late2[,i]=factor(j7_late2[,i],levels=sort(unique(j7_late2[,i])),labels=c("<Q3","\u2265Q3"))
  } 
  else if(all(c(0,1) %in% unique(j7_late2[,i]))){
    j7_late2[,i]=factor(j7_late2[,i],levels=sort(unique(j7_late2[,i])),labels=c("Absent","Present"))}
}
str(j7_late2[,selected.late])

library(glmtoolbox)

exposure=selected.late
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
numeric.vars=c("age","ga_bv_visit_wk")

#label exposure variables
label(j7_late2$Lactobacillus_crispatus)="L. crispatus"
label(j7_late2$Lactobacillus_iners)="L. iners"

source(file.path(path,"Functions/extract_gee_results_by_subset.rds"))

table.s9_late=data.frame()
for(v in exposure){
  
  all.vars=union(v,covars)
  
  model_table=extract_gee_results_by_subset(
    dataset = j7_late2,
    outcome= "preterm2",
    cluster_id = "sectorid",
    all.vars = all.vars,
    exposure = v,
    numeric.vars = numeric.vars,
    subset_var = "visit",
    subgroups = "Late pregnancy")
  model_table[1,1]=label(j7_late2[,v])
  model_table$index=paste0(v," : ", 0:length(levels(j7_late2[,v])))
  table.s9_late=rbind(table.s9_late,model_table)
}
View(table.s9_late)


###Merge Early and Late
table.s9=merge(table.s9_early,table.s9_late,all=T)
table.s9=table.s9[order(table.s9$index),]
table.s9=subset(table.s9,select=-c(index))
rownames(table.s9)=1:nrow(table.s9)
View(table.s9)

##L. crispatus and L. iners both included in model

# Early pregnancy

table.s9_early=extract_gee_results_by_subset(
  dataset = j7_early2,
  outcome= "preterm2",
  cluster_id = "sectorid",
  all.vars = union(exposure,covars),
  exposure = exposure,
  numeric.vars = numeric.vars,
  subset_var = "visit",
  subgroups = "Early pregnancy")
table.s9_early$index=paste0(exposure," : ",unlist(sapply(sapply(j7_early2[,exposure],levels),function(x){0:length(x)})))
View(table.s9_early)

# Late pregnancy

table.s9_late=extract_gee_results_by_subset(
  dataset = j7_late2,
  outcome= "preterm2",
  cluster_id = "sectorid",
  all.vars = union(exposure,covars),
  exposure = exposure,
  numeric.vars = numeric.vars,
  subset_var = "visit",
  subgroups = "Late pregnancy")
table.s9_late$index=paste0(exposure," : ",unlist(sapply(sapply(j7_late2[,exposure],levels),function(x){0:length(x)})))
View(table.s9_late)

###Merge Early and Late
table.s9=merge(table.s9_early,table.s9_late,all=T)
table.s9=table.s9[order(table.s9$index),]
table.s9=subset(table.s9,select=-c(index))
rownames(table.s9)=1:nrow(table.s9)
View(table.s9)


# Suppl. Table 10: Associations by multivariable log-binomial regression fitted by GEE between preterm birth and change in relative abundance from early to late pregnancy of key Lactobacilli --------------------------------------------------------

##Keep subset with early and late visits
ids=intersect(analytic_dataset$id[which(analytic_dataset$visit=="Early pregnancy" & !is.na(analytic_dataset$CST))],analytic_dataset$id[which(analytic_dataset$visit=="Late pregnancy" & !is.na(analytic_dataset$CST))])
j7_overlap=subset(analytic_dataset,id %in% ids)

selected=c("Lactobacillus_crispatus", "Lactobacillus_gasseri", "Lactobacillus_jensenii", "Lactobacillus_iners", "Lactobacillus_reuteri", "g_Ureaplasma", "g_Mycoplasma")
##Calculate early to late difference
for(v in selected){
  j7_overlap[which(j7_overlap$visit=="Early pregnancy"),paste(v,"_change",sep="")]=j7_overlap[which(j7_overlap$visit=="Late pregnancy"),v]-j7_overlap[which(j7_overlap$visit=="Early pregnancy"),v]
}
j7_overlap=subset(j7_overlap,visit=="Early pregnancy")
selected=paste0(selected,"_change")

##Scale variables to reflect a 10% increase in each species
j7_overlap[,grep("_change",names(j7_overlap),value=F,fixed=F)]=apply(j7_overlap[,grep("_change",names(j7_overlap),value=F,fixed=F)],2,function(x){x*10})
label(j7_overlap$Lactobacillus_iners_change)="10% Increase in L. iners Relative Abundance"
label(j7_overlap$Lactobacillus_gasseri_change)="10% Increase in L. gasseri Relative Abundance"
label(j7_overlap$Lactobacillus_jensenii_change)="10% Increase in L. jensenii Relative Abundance"
label(j7_overlap$Lactobacillus_crispatus_change)="10% Increase in L. crispatus Relative Abundance"
label(j7_overlap$Lactobacillus_reuteri_change)="10% Increase in L. reuteri Relative Abundance"
label(j7_overlap$g_Ureaplasma_change)="10% Increase in g_Ureaplasma Relative Abundance"
label(j7_overlap$g_Mycoplasma_change)="10% Increase in g_Mycoplasma Relative Abundance"

library(glmtoolbox)
exposure=selected
covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")
numeric.vars=c(selected,"age","ga_bv_visit_wk")

source(file.path(path,"Functions/extract_gee_results_by_subset.rds"))

table.s10=data.frame()
for(v in exposure){
  
  all.vars=c(v,covars,gsub("_change","",v)) #Also adjust for Early pregnancy relative abundance
  
  model_table=extract_gee_results_by_subset(
    dataset = j7_overlap,
    outcome= "preterm2",
    cluster_id = "sectorid",
    all.vars = all.vars,
    exposure = v,
    numeric.vars = c(numeric.vars,gsub("_change","",v)),
    subset_var = "visit",
    subgroups = "Early pregnancy")
  model_table[1,1]=label(j7_overlap[,v])
  model_table$index=v
  table.s10=rbind(table.s10,model_table)
}

##Re-label column headers
names(table.s10)=c("Variable","N","aRR(95%CI)","pvalue","index")
table.s10=subset(table.s10,select=-c(index))
View(table.s10)


# Supp. Table 3: CST Transitions among those with samples available at early and late pregnancy --------

##########Code CST transitions from Early to Late
####Keeping CSTS III and IV separate
##Exclude the Postpartum visit
j7_subset.wide=subset(analytic_dataset, visit %in% c("Early pregnancy","Late pregnancy"), select=c(id,visit,CST2))
j7_subset.wide=reshape(j7_subset.wide,v.names="CST2",timevar="visit",idvar="id",direction="wide")
length(unique(j7_subset.wide$id))
j7_subset.wide$transition=paste(j7_subset.wide$`CST2.Early pregnancy`,j7_subset.wide$`CST2.Late pregnancy`,sep =" to ")
j7_subset.wide$transition[grep("NA",j7_subset.wide$transition)]=NA

##Recode transition groups
j7_subset.wide$transition_cat=NA
j7_subset.wide$transition_cat[which(j7_subset.wide$transition =="I,II,V to I,II,V")]="I,II,V persistent"
j7_subset.wide$transition_cat[which(j7_subset.wide$transition =="III to III")]="III persistent"
j7_subset.wide$transition_cat[which(j7_subset.wide$transition =="IV to IV")]="IV persistent"
j7_subset.wide$transition_cat[which(j7_subset.wide$transition %in% c("III to I,II,V","IV to I,II,V"))]="III or IV to I,II,V"
j7_subset.wide$transition_cat[which(j7_subset.wide$transition %in% c("IV to III"))]="IV to III"
j7_subset.wide$transition_cat[which(j7_subset.wide$transition %in% c("I,II,V to III"))]="I,II,V to III"
j7_subset.wide$transition_cat[which(j7_subset.wide$transition %in% c("I,II,V to IV","III to IV"))]="I,II,III,V to IV"
table(j7_subset.wide$transition,j7_subset.wide$transition_cat,useNA = "ifany")
##Make it a factor variable
j7_subset.wide$transition_cat=factor(j7_subset.wide$transition_cat,levels=c("I,II,V persistent","III persistent","IV persistent","III or IV to I,II,V","IV to III","I,II,V to III","I,II,III,V to IV"))
label(j7_subset.wide$transition_cat)="CST Transitions"

##Merge transition categories with the dataset.
##Lag it so the early visit data align with the Early to Late transitions
j7_subset2=merge(subset(analytic_dataset,visit=="Early pregnancy"),j7_subset.wide,all=T)

##Tabulate transition frequencies
tab=table(j7_subset2$transition)
ftab=paste0(tab,"(",
         sprintf("%.1f",prop.table(tab)*100),"%)")
names(ftab)= names(tab)
##Format table
table.s3=cbind(sapply(strsplit(names(tab)," to "),"[",1),sapply(strsplit(names(tab)," to "),"[",2),ftab)
##Add column names to table
colnames(table.s3)=c("Early pregnancy CST","Late pregnancy CST","N(%)")
rownames(table.s3)=1:nrow(table.s3)
knitr::kable(table.s3)


# Suppl. Table 4: Associations between CSTs and Preterm Birth in Early and Late Pregnancy --------

##Early
j7_subset_table=subset(analytic_dataset,visit=="Early pregnancy")

j7_subset_table$subCST2=j7_subset_table$subCST
j7_subset_table$subCST2[grep("IV-C",j7_subset_table$subCST2)]="IV-C"
j7_subset_table$subCST2[grep("IV-A",j7_subset_table$subCST2)]="IV-A"
j7_subset_table$subCST2[grep("IV-B",j7_subset_table$subCST2)]="IV-B"
j7_subset_table$subCST2=factor(j7_subset_table$subCST2,levels=na.omit(unique(j7_subset_table$subCST2)[order(unique(j7_subset_table$subCST2))]),labels=na.omit(unique(j7_subset_table$subCST2)[order(unique(j7_subset_table$subCST2))]))
table(j7_subset_table$subCST2,j7_subset_table$subCST,useNA = "ifany")
label(j7_subset_table$subCST2)="sub Community State Type"

numeric_vars=NULL
all_vars=c("CST2","subCST2")

table.s4_early=table_one(d=subset(j7_subset_table,
                  select=c('id','preterm',all_vars)),
                  group="preterm",
                  uid="id",
                  numeric_vars=numeric_vars, 
                  all_vars=NULL,include_pvalues=T,
                  include_total_sample=T,
                  count_missing=F,
                  split_binary_vars=T)
table.s4_early=table.s4_early[,c("Variable",grep(paste0(c("Overall",levels(j7_subset_table$preterm)),collapse="|"),names(table.s4_early),value = T),"p-value")]
names(table.s4_early)[-1]=paste("Early Pregnancy",names(table.s4_early)[-1])
table.s4_early$index=1:nrow(table.s4_early)
View(table.s4_early)


##Late
j7_subset_table=subset(analytic_dataset,visit=="Late pregnancy")

j7_subset_table$subCST2=j7_subset_table$subCST
j7_subset_table$subCST2[grep("IV-C",j7_subset_table$subCST2)]="IV-C"
j7_subset_table$subCST2[grep("IV-A",j7_subset_table$subCST2)]="IV-A"
j7_subset_table$subCST2[grep("IV-B",j7_subset_table$subCST2)]="IV-B"
j7_subset_table$subCST2=factor(j7_subset_table$subCST2,levels=na.omit(unique(j7_subset_table$subCST2)[order(unique(j7_subset_table$subCST2))]),labels=na.omit(unique(j7_subset_table$subCST2)[order(unique(j7_subset_table$subCST2))]))
table(j7_subset_table$subCST2,j7_subset_table$subCST,useNA = "ifany")
label(j7_subset_table$subCST2)="sub Community State Type"

numeric_vars=NULL
all_vars=c("CST2","subCST2")

table.s4_late=table_one(d=subset(j7_subset_table,
                                  select=c('id','preterm',all_vars)),
                         group="preterm",
                         uid="id",
                         numeric_vars=numeric_vars, 
                         all_vars=NULL,include_pvalues=T,
                         include_total_sample=T,
                         count_missing=F,
                         split_binary_vars=T)
table.s4_late=table.s4_late[,c("Variable",grep(paste0(c("Overall",levels(j7_subset_table$preterm)),collapse="|"),names(table.s4_late),value = T),"p-value")]
names(table.s4_late)[-1]=paste("Late Pregnancy",names(table.s4_late)[-1])
table.s4_late$index=1:nrow(table.s4_late)
View(table.s4_late)

table.s4=merge(table.s4_early,table.s4_late)
table.s4=table.s4[order(table.s4$index),]
table.s4=subset(table.s4,select=-c(index))
View(table.s4)


# Suppl. Figure 5: L. crispatus in late pregnancy --------------------------------------------------------

##Late Pregnancy
library(mgcv) 
library(sandwich)
library(glmtoolbox)

covars=c("trt","agecat3_18","parity3_v2","bmicat3",'edu3',"ssreligion","lsi2","ga_bv_visit_wk","bvtrt_2")

exposure="Lactobacillus_crispatus"

all.vars=union(exposure,covars)
  
model.data=na.omit(subset(analytic_dataset,visit=="Late pregnancy",select=which(names(analytic_dataset) %in% c("preterm2","sectorid",all.vars))))
  
##Find best fitting K for the spline fit
K=50
AICs=NULL
for(k in 4:K){
  equation=paste("preterm2","~s(",exposure,",k=k,bs='cr')",sep="")
  model=try(gam(as.formula(equation),data=model.data,family=binomial(link="logit")))
  if(any(class(model)=="try-error")) next
  AIC.now=AIC(model)
  names(AIC.now)=k
  AICs=c(AICs,AIC.now)
  rm(model,equation,AIC.now)
};rm(k)
best.k=as.numeric(names(which.min(AICs)))
print(best.k)
  
##Simple linear model equation
lm.equation=paste("preterm2","~",exposure,sep="")

##Simple non-linear model equation
sm.equation=paste("preterm2","~s(",exposure,",k=best.k,bs='cr')",sep="")

##Determine significance of the non-linear fit
#Fit simple non-linear model
sm.gamm_fit <- try(gamm(
  as.formula(sm.equation),family=binomial(link="logit"),
  random = list(sectorid= ~1),data=model.data,
))

#Fit simple linear model
lm.gamm_fit <- try(gamm(
  as.formula(lm.equation),family=binomial(link="logit"),
  random = list(sectorid= ~1),data=model.data
))

#Compare non-linear vs linear fits
nonlin.mixed.p=anova.gam(lm.gamm_fit$gam,sm.gamm_fit$gam)$p.pv[2]
nonlin.mixed.p

##Multivariale non-linear model
sm.equation.full=paste("preterm2","~s(",exposure,",k=best.k,bs='cr')+",paste0(covars,collapse="+"),sep="")
sm.model.full=gam(as.formula(sm.equation.full),data=model.data,family=binomial(link="logit"),gamma=.1)
##Generate data for curve estimate from the non-linear model
eval(parse(text=paste0("for.plot=predict(sm.model.full,newdata =data.frame(",exposure,"=seq(0,max(model.data[,exposure]),length.out=200),parity3_v2=0,lsi2='≥ -0.20859',ga_bv_visit_wk=mean(model.data$ga_bv_visit_wk),ssreligion='Muslim',edu3='Class 1-7',bmicat3='Normal weight',trt='Placebo',bvtrt_2='No',agecat3_18='18-29'),type='response',se.fit = T)")))
eval(parse(text=paste0("for.plot$",exposure,"=seq(0,max(model.data[,exposure]),length.out=200)")))
for.plot=as.data.frame(for.plot)
for.plot$upper=for.plot$fit+(1.96*for.plot$se.fit)
for.plot$lower=for.plot$fit-(1.96*for.plot$se.fit)
for.plot=for.plot[order(for.plot[,exposure]),]
  
vert.max=for.plot[,exposure][for.plot$upper<0.2108802][which.max(for.plot$upper[for.plot$upper<0.2108802])]
vert.min=for.plot[,exposure][for.plot$lower>0.2108802][which.min(for.plot$lower[for.plot$lower>0.2108802])]
  
ymax=max(max(for.plot$upper)+.2,1)
  
plot(for.plot$fit~for.plot[,exposure],type="l",xlab=bquote(italic(.(gsub("_|g_", " ", exposure))) * " relative abundance"),ylab="Probability of Preterm",
       xaxt="n",ylim=c(0,ymax))
  lines(for.plot$upper~for.plot[,exposure],lty="dashed",col="black")
  lines(for.plot$lower~for.plot[,exposure],lty="dashed",col="black")
  axis(1,at=seq(0,ceiling(max(for.plot[,exposure])/.05)*.05,length.out=11),labels = paste0(sprintf('%.2f',seq(0,ceiling(max(for.plot[,exposure])/.05)*.05,length.out=11)*100),"%"))
  rug(model.data[,exposure],col=scales::alpha("black",.2))
  rug(model.data[,exposure][model.data$preterm2==1],col=scales::alpha("red",.2))
  text((ceiling(max(for.plot[,exposure])/.01)*.01)-.008,ymax-.15,paste0("p-value for Non-linear fit",ifelse(nonlin.mixed.p<0.001,"<0.001",paste0("=",sprintf('%.3f',nonlin.mixed.p)))),adj=1)
  abline(h=0.2108802,col="grey")
  if(any(for.plot$lower>0.2108802)) abline(v=vert.min ,col="grey")
  if(any(for.plot$upper<0.2108802)) abline(v=vert.max ,col="grey")
  if(any(for.plot$lower>0.2108802)) text(y=0.2108802-.02,x=vert.min,pos=4,offset=.6,labels=paste0(sprintf('%.1f',vert.min*100),"%"))
  if(any(for.plot$upper<0.2108802)) text(y=0.2108802+.02,x=vert.max,pos=4,offset=.6,labels=paste0(sprintf('%.1f',vert.max*100),"%"))
  
 
 