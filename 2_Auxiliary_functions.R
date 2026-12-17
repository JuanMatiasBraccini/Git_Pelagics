# Data functions ----------------------------------------------------------
fn_read_xlsx <- function(path,sheets=NULL)
{
  if(is.null(sheets)) sheets <- excel_sheets(path)
  all_data <- setNames(lapply(sheets, read_excel, path = path), sheets)
}
fn_clean.head <- function(df)
{
  h1 <- names(df)
  h2 <- as.character(df[1, ])
  h2 <-ifelse(h2=="NA",'',h2)
  h1[grepl("^\\.\\.\\.\\d+$", h1) | h1 == "0.15"] <- NA
  for (i in 1:length(h1))
  {
    if (is.na(h1[i]) && !is.na(h1[i - 1])) h1[i] <- h1[i - 1]
  }
  combined_names <- ifelse(is.na(h1), h2,ifelse(is.na(h2), h1, paste(h1, h2, sep = ".")))
  combined_names <- gsub("\\.$", "",gsub("\\.+", ".", combined_names))
  names(df) <- make.names(combined_names, unique = TRUE)
  df <- df[-1, ]
  df <- type.convert(df, as.is = TRUE)
  return(df)
}

# Plotting functions ----------------------------------------------------------
my_theme <- function(Ttl.siz=18,Sbt.siz=16,str.siz=12,strx.siz=12,cap.siz=10,
                  lgT.siz=14,leg.siz=12,axs.t.siz=10,axs.T.siz=14)
{
  #font<-windowsFonts("Arial" = windowsFont("Arial"))
  #font="Arial"  #"TT Courier New"  "TT Arial"  "TT Times New Roman"
  theme_bw()%+replace% 
    theme(
      #panel
      panel.background = element_blank(),
      panel.border = element_rect(colour = "black", fill=NA, linewidth=1.15),
      
      #grid elements
      panel.grid.major = element_blank(),    #strip major gridlines
      panel.grid.minor = element_blank(),    #strip minor gridlines
      axis.line = element_line(colour = "black"),
      #axis.ticks = element_line(),          #strip axis ticks
      
      # strip background
      strip.background = element_rect(
        fill = "grey90",
        colour = "grey90"),
      
      #text elements
      #title
      plot.title = element_text(             
        # family = font,                           
        size = Ttl.siz,                         
        face = 'bold',                           #bold typeface
        hjust = 0,                               #left align
        vjust = 2),                              #raise slightly
      
      #subtitle
      plot.subtitle = element_text(          
        # family = font,                           
        size = Sbt.siz,
        hjust = 0,                               #left align
        vjust = 2),                         
      
      #strip legend
      strip.text = element_text(
        # family = font,
        size = str.siz),
      strip.text.x = element_text(
        # family = font,
        size = strx.siz,
        margin = margin(.1,0,.1,0, "cm")),
      
      
      #caption
      plot.caption = element_text(          
        # family = font,                           
        size = cap.siz,                          
        hjust = 1),                             #right align
      
      #legend
      legend.title=element_text(
        # family = font,
        size=lgT.siz),
      legend.text=element_text(
        # family = font,
        size=leg.siz),
      
      #axis titles
      axis.title = element_text(             
        # family = font,                          
        size = axs.T.siz),                     
      
      #axis text
      axis.text = element_text(              
        # family = font,                          
        size = axs.t.siz)                       
    )
}
ggsave <- function(..., bg = "white") ggplot2::ggsave(..., bg = bg)  #wrapper to fix the black background created by Windows
fn.display.meta.data <- function(Species, Assessment, Biology)
{
  #Species occurrence in WA and in catches
  Common.Name.lvls<-Species|>
    distinct(CAAB.code,Common.Name)|>
    arrange(CAAB.code)|>
    pull(Common.Name)
  Species<-Species|>
    mutate(Sp=factor(Common.Name,levels=Common.Name.lvls),
           Caught=ifelse(!is.na(RSSpesiesID),'Yes','No'))
  p1<-Species|>
    ggplot(aes(Sp,fill=Caught))+
    geom_bar()+
    coord_flip()+
    my_theme()%+replace% 
    theme(axis.title.x = element_blank(), 
          axis.text.x  = element_blank(), 
          axis.ticks.x = element_blank(),
          axis.title.y = element_blank())  
  
  #Number of species by group, max assessment and bioregion for all species   
  p2<-Species|>
    filter(!is.na(WA.group))|>
    mutate(Level.assessment=as.character(Level.assessment))|>
    group_by(Caught,WA.group,Level.assessment)|>
    tally()|>
    ggplot(aes(Level.assessment,n, fill=Caught))+
    geom_col()+
    facet_wrap(~WA.group)+
    my_theme()
  
  #max assessment level for assessed species
  p3<-Assessment|>
    mutate(Level=paste('Level',Level))|>
    ggplot(aes(Species,fill=Management))+
    geom_bar()+
    coord_flip()+
    facet_wrap(~Level)+
    my_theme()%+replace% 
    theme(axis.title.x = element_blank(), 
          axis.text.x  = element_blank(), 
          axis.ticks.x = element_blank(),
          axis.title.y = element_blank(),
          legend.position = 'bottom')
  
  
  #available life history
  p4<-Biology|>
    gather(Param,Value,-c(Species,Param.Stocks))|>
    ggplot(aes(Species,Value,fill=Param.Stocks))+
    geom_col(position = "dodge")+
    coord_flip()+
    facet_wrap(~Param, scales='free_x')+
    my_theme(strx.siz=10)%+replace% 
    theme(axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          legend.position = 'bottom',
          legend.title=element_blank())+
    guides(fill = guide_legend(nrow = 1))
  
  return(list(p1=p1, p2=p2, p3=p3, p4=p4))
}