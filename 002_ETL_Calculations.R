
# Setting Environment

datapath <- paste0(rawPath)

#Importing the Raw files for analysis

App_StoreDetails <- setDT(read_excel(paste0(datapath,"01_Google_App_Store_Details.xlsx")))
App_Names_Categories <- setDT(read_excel(paste0(datapath,"02_App_Names_Categories.xlsx")))
App_Pricing_Per_Pop_Up <-setDT(read_excel(paste0(datapath,"03_Pricing_Per_Pop_Up.xlsx")))

# Merge App_StoreDetails with App_Names_Categories by App ID and Category ID

merged <- merge(App_StoreDetails,App_Names_Categories,by.x = c("App_ID","Category_ID"),by.y = c("App_ID","Category_ID"),all = TRUE)

# Removing the special character for better analysis

merged[,Installs:= gsub("\\+","",Installs)]
merged[,Installs:= gsub("\\,","",Installs)]
merged[,Installs:= as.numeric(Installs)]


# Retrieving unique Buckets combination from Pricing_Per_Pop_Up dataset

App_Pricing_Per_Pop_Up[,Rating:= gsub("\\,",".",Rating)]
UniqueCombo  <- unique(App_Pricing_Per_Pop_Up[,c("Reviews_Bucket","Installs_Buckets","Rating","Price_Per_Pop_up")])



#Calculation of total price
merged[,TotalPrice := ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==0.0,5,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000000 & Rating==0.0,5,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==0.0,5,
ifelse(Reviews== 0 & Installs >= 1 & Installs <= 1000000& Rating==0.0,1,
ifelse(Reviews==0 & Installs==0 & Rating==0.0,0,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==1.0,10,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==1.2,10,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==1.4,10,       
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==1.5,10,       
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==1.6,10,       
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==1.7,10,       
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==1.7,30,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==1.8,10,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==1.8,30,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==1.9,10,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.0,10,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==2.0,30,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.1,30,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==2.1,30,
ifelse(Reviews>= 1 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==2.2,10,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==2.2,20,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.3,10,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.4,10,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==2.4,30,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.5,10,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==2.5,30,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==2.5,30,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.6,10,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.7,10,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==2.7,30,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==2.7,30,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.8,10,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==2.8,30,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==2.8,30,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.9,10,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==2.7,10,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==2.9,30,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.0,40,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.0,50,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.0,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.0,80,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.1,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.1,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.1,80,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.2,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.2,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.2,80,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.3,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.3,70,0)))))))))))))))))))))))))))))))))))))))))))))))))]

merged[,TotalPrice := ifelse(Reviews>= 1000000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.3,80,
ifelse(Reviews>= 1 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.4,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.4,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.4,80,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.5,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.5,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.5,80,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.6,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.6,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.6,80,
ifelse(Reviews> 1000000  & Installs >= 1000000 & Installs <=1000000000 & Rating==3.7,100,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.7,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs > 1000000000 & Rating==3.7,90,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.7,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.7,80,
ifelse(Reviews> 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.8,100,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.8,40,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.8,50,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.8,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.8,80,
ifelse(Reviews> 1000000 & Installs > 1000000000  & Rating==3.9,110,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==3.9,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs > 1000000000  & Rating==3.9,90,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==3.9,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==3.9,80,
ifelse(Reviews> 1000  & Installs >= 1 & Installs >100000000 & Rating==4.0,110,
ifelse(Reviews> 1000000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.0,100,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.0,40,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.0,50,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.0,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.0,80,
ifelse(Reviews> 1000000  & Installs > 1000000000  & Rating==4.1,110,
ifelse(Reviews> 1000000  & Installs >= 1000000 & Installs <=1000000000 & Rating==4.1,100,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.1,40,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.1,50,
ifelse(Reviews>= 1000000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.1,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.1,80,
ifelse(Reviews> 1000000 & Installs > 1000000000  & Rating==4.2,110,
ifelse(Reviews> 1000000  & Installs >= 1000000 & Installs <=1000000000 & Rating==4.2,100,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.2,40,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.2,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.2,80,
ifelse(Reviews> 1000000 & Installs > 1000000000  & Rating==4.3,110,
ifelse(Reviews> 1000000  & Installs >= 1000000 & Installs <=1000000000 & Rating==4.3,100,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.3,40,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.3,50,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.3,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.3,80,
ifelse(Reviews> 1000000 & Installs > 1000000000 & Rating==4.4,110,TotalPrice)))))))))))))))))))))))))))))))))))))))))))))))))]

merged[,TotalPrice := ifelse(Reviews> 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.4,100,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.4,40,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.4,50,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.4,70,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.4,80,
ifelse(Reviews> 1000  & Installs >= 1000000000 & Rating==4.5,500,
ifelse(Reviews> 1000000  & Installs >= 1000000 & Installs <=1000000000 & Rating==4.5,400,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.5,150,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.5,200,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.5,250,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.5,307,
ifelse(Reviews>1000000  & Installs >= 1000000 & Installs <=1000000000 & Rating==4.6,400,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.6,150,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.6,200,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.6,250,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.6,300,
ifelse(Reviews> 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.7,400,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.7,150,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.7,250,
ifelse(Reviews>= 1000000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.7,300,
ifelse(Reviews> 1000000 &  Installs >= 1000000 & Installs <=1000000000 & Rating==5.8,400,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.8,150,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.8,250,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.8,300,
ifelse(Reviews>= 1 & Reviews <= 1000 & Installs >= 1 & Installs <=1000000 & Rating==4.9,150,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==4.9,250,
ifelse(Reviews>= 1000 & Reviews <= 1000000 & Installs >= 1000000 & Installs <=1000000000 & Rating==4.9,300,
ifelse(Reviews>= 1 & Reviews <= 1000000 & Installs >= 1 & Installs <=1000000 & Rating==5.0,150,TotalPrice))))))))))))))))))))))))))))]


# Apps chategory that Clients want to advertise on       

Clients <- merged[Genre=="Auto & Vehicles" | Genre =="House & Home"| Genre =="Events" | Content_Rating=="Teen"]


# Saving the Workings to CVS in prep for Power BI Visualisation

write.csv(merged,paste(savedata,"Detailed.csv"))
write.csv(Clients,paste(savedata,"Clients.csv"))
