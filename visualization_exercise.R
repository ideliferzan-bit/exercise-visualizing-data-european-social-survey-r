

#loading rlang and checking version in memory
library(rlang)

getNamespaceVersion("rlang")

#download and register ess7
install.packages("haven", repos = "https://cloud.r-project.org")

ess_user_id <- Sys.getenv("ESS_USER_ID")
if (!nzchar(ess_user_id)) {
  stop("Set ESS_USER_ID in your environment before downloading data.")
}

#time for download
options(timeout = 600)

#request ess round7 integrated file
ess_url <- paste0(
    "https://api.ess.sikt.no/v1/data/dataFile/",
    "10.21338/ess7e02_3",
    "?userId=", URLencode(ess_user_id, reserved = TRUE),
    "&fileFormat=sav",
    "&recodeMissingValues=true"
)

#download directly from ess and import
dat <- haven::read_sav(ess_url)

dim(dat)

#lookingout for variables, mean etc...
install.packages("labelled", repos = "https://cloud.r-project.org")

library(labelled)

labelled::look_for(dat, 'poor')

attributes(dat$eimpcnt)

table(dat$eimpcnt)

summary(dat$dweight)

summary(dat$pspwght)

#focusing on eimpcnt, renaming, ordered factor
attributes(dat$eimpcnt)$labels

dat$allow.f<-to_factor(dat$eimpcnt, drop_unused_labels = TRUE, ordered = TRUE)
table(dat$allow.f, dat$cntry) #distribution of responses per country

#install questionr
install.packages("questionr", repos = "https://cloud.r-project.org")


#getting a weighted count per country
library(questionr)

temp.table <- questionr::wtd.table(
  x = dat$allow.f,
  y = as.character(dat$cntry),
  weights = dat$pspwght,
  useNA = "no"
)

#create allow.f
dat$allow.f <- labelled::to_factor(
  dat$eimpcnt,
  drop_unused_labels = TRUE,
  ordered = TRUE
)

admission <- factor(
  as.character(dat$allow.f),
  levels = levels(dat$allow.f),
  ordered = TRUE
)

country <- factor(as.character(dat$cntry))
survey_weight <- as.numeric(dat$pspwght)

round(temp.table, 0)

#relative percentages
temp.cprop.table<-questionr::cprop(temp.table, digits=0, total=FALSE, n=FALSE, percent=TRUE)
temp.cprop.table

#making countries rows and a data frame
pt<-as.data.frame.matrix(t(temp.cprop.table))
pt<-pt[rownames(pt)!='All',]

#creating new columns for later use
pt$afewplus <- pt[ , 'Allow a few'] + pt[, 'Allow many to come and live here']
pt$someplus <- pt[, 'Allow a few'] + pt[ , 'Allow some'] + pt[, 'Allow many to come and live here']

#order dataset
pt <- pt[order(pt$`Allow none`, decreasing = TRUE),]


#visualization of diverging stacked bar chart, starting with an empty plot with only x and y, then iterate with looğ over the rows of data for a rectangle for share of each category, and adding indicators for countries by reference to name of rows of data
dir.create("output", showWarnings = FALSE)
grDevices::pdf(file.path("output", "immigration-attitudes.pdf"), width = 12, height = 8)

plot(NULL,
     xlim=c(1, dim(pt)[1]),
     ylim=c(-max(pt[, 'Allow none']), max(pt$someplus)))

for (i in 1:dim(pt)[1]){
  rect(xleft = i - 0.25, xright = i + 0.25, ybottom = 0 - pt[i , 'Allow none'], ytop = 0, col='red3')
  rect(xleft = i - 0.25, xright = i + 0.25, ybottom = 0, ytop = 0 + pt$someplus[i], col='lightgreen')
  rect(xleft = i - 0.25, xright = i + 0.25, ybottom = 0, ytop = 0 + pt[i , 'Allow a few'] + pt[i, 'Allow some'], col='green3')
  rect(xleft = i - 0.25, xright = i + 0.25, ybottom = 0, ytop = 0 + pt[i , 'Allow some'], col='darkgreen')

  text (rownames(pt)[i], x = i, y = 0 + pt$someplus[i] + 4)

}

#playing with color palette
background.color = rgb(248, 244, 255, max=255)

dark.color = rgb(24, 24, 38, max=255)

red.1 = rgb(237, 41, 57, max=255)
green.1 = rgb(0, 173, 67, max=255)
green.dark = rgb(0, 66, 26, max=255)
green.light = rgb(15, 255, 108, max=255)

blue.twitter = rgb (29, 161, 242, max=255)

#annotation with axes, titles, gridlines, legends, etc.
#axes
install.packages("plyr", repos = "https://cloud.r-project.org")

library(plyr)
y.min <- plyr::round_any(max(pt[, 'Allow none']), accuracy = 10, f = ceiling)
y.max <- plyr::round_any(max(pt$someplus), accuracy = 10, f = ceiling)

#adding a custom vertical axis
axis (2, #indicates which axis: 1 is bottom and clockwise from there, so 2 is left
      line = 0, #position in terms of region
      lwd = 1, #width of axis lines
      tck = -0.01, #length of axis tick marks
      col = dark.color, #color of actual line
      col.axis = dark.color, #colors of actual labels
      cex.axis = 1, #font size of axis labels
      font=2, #font type boldd
      at=seq(-y.min, y.max, 10), #place of labels
      labels= paste0(c(rev(seq(0, y.min, 10)), seq(10, y.max,10)),
"%"),
      las=1
)

#custom gridlines by adding horizontal and vertical lines with colors and zero is widened for visibility
abline(h=seq(-50,100,10), col='white', lwd=1)
abline(h=0, col='white', lwd=3)

#titles etc.
offset = 0.01 #distance from corners of plotting area
mtext.title = 2 #scaling factor for font size

mtext(expression(bold('Allow many/few immigrants from poorer countries in Europe to come and live here')), #literal title
      side = 3, #which side of plot to include
      line = 2, #position of text in figure region
      adj = 0, #gorizontal adjustment of text, 0 is left
      padj = 1, #vertical adjustment of text, 1 is top
      outer = TRUE, #whether the plot in marings
      at = offset, #offset position from the corners of plotting area
      font=1, #font type
      col=dark.color, #font color
      cex = mtext.title #font size
      )

#custom legend on top of the figure, plot the text of legend labels, add different symbols with colors
mtext.subtitle = 1.5 #scaling favtor for size of font
mtext(expression(italic("Share of people who answer: 'None' 'Some' 'A few' 'Many'")),
      side = 3, line = 0, adj = 0, padj = 1, outer = TRUE, at = offset,
      font=1, col=dark.color, cex = mtext.subtitle)

par(xpd = TRUE) #turn on plotting outside figure region
points(x = 5.4, y = 118, pch = 15, cex = 10, col=red.1) #adding a rectangle with color
points(x = 5.4 + 2*3.7, y = 118, pch = 15, cex = 10, col=green.1)
points(x = 5.4 + 3*3.7, y = 118, pch = 15, cex = 10, col=green.light)

#order
y.min <- plyr::round_any(max(pt[, 'Allow none']), accuracy = 10, f = ceiling)
y.max <- plyr::round_any(max(pt$someplus), accuracy = 10, f = ceiling)
offset = 0.01
mtext.title = 1.8
mtext.subtitle = 1.5
mtext.sign = 0.8

par(mfrow=c(1,1), #number and distrib of plots
    oma=c(1,0,3,0), #size of outer margins to be specified on the four sides of the plot (can be specified in inches as well with mai)
    bty='n', #no box
    cex = 1.25, #magnification of text and symbols
    xpd = FALSE, #clipping of plotting to figure region
    ann = FALSE, #switch off titles,
    #yaxt = n switch of y axis, do not do this here, it cannot be overriden with axis()
    #xaxt = n switch of x axis
    bg=background.color #background color
)

plot(NULL, xlim=c(1, dim(pt)[1]), ylim=c(-y.min, y.max), yaxt = 'n', xaxt = 'n') #empty plot

axis (2,
      line = 0, #position
      tck = -0.01,
      col = dark.color, #actual line
      col.axis = dark.color, #colors of labels
      cex.axis = 1,
      font=2, #font type bold
      at=seq(-y.min, y.max, 10), #where to put labels
      labels= paste0(c(rev(seq(0, y.min, 10)), seq(10, y.max,10)),
"%"),
      las=1
)


for (i in 1:dim(pt) [1]){
  rect(xleft = i - 0.25, xright = i + 0.25, ybottom = 0 - pt[i , 'Allow none'], ytop =  0, col=red.1, border=red.1)
  rect(xleft = i - 0.25, xright = i + 0.25, ybottom = 0, ytop =  0 + pt$someplus[i], col=green.light, border=green.light)
  rect(xleft = i - 0.25, xright = i + 0.25, ybottom = 0, ytop =  0 + pt[i , 'Allow a few'] + pt[i , 'Allow some'], col=green.1, border=green.1)
  rect(xleft = i - 0.25, xright = i + 0.25, ybottom = 0, ytop =  0 + pt[i , 'Allow some'], col=green.dark, border=green.dark)
}
abline(h=seq(-50,100,10), col='white', lwd=1)
abline(h=0, col='white', lwd=3)

#now so it is not crossed by the gridlines
for (i in 1:dim(pt)[1]){
  text (rownames(pt)[i], x = i, y = 0 + pt$someplus[i] + 4, font=2)
}

#adding title
mtext(expression(bold('Allow many/few immigrants from poorer countries in Europe to come and live here')),
      side = 3, line = 2, adj = 0, padj = 1, outer = TRUE, at = offset,
      font=1, col=dark.color, cex = mtext.title)
mtext(expression(italic("Share of people who answer: 'None' 'Some' 'A few' 'Many'")),
       side = 3, line = 0, adj = 0, padj = 1, outer = TRUE, at = offset,
       font=1, col=dark.color, cex = mtext.subtitle)

par(xpd = TRUE)
points(x = 5.4, y = 118, pch = 15, cex = 10, col=red.1)
points(x = 5.4 + 3.7, y = 118, pch = 15, cex = 10, col=green.dark)
points(x = 5.4 + 2*3.7, y = 118, pch = 15, cex = 10, col=green.1)
points(x = 5.4 + 3*3.7, y = 118, pch = 15, cex = 10, col=green.light)

#adding data and author tags
mtext(text=expression("Data: " * phantom("European Social Survey, Wave 7 [2014]")),
      side=1, line=-1, outer=T, at = offset + 0.03, col=dark.color, cex=mtext.sign, font=1, adj=0, padj=1)
mtext(text=expression(phantom("Data: ") * "European Social Survey, Wave 7 [2014]"),
      side=1, line=-1, outer=T, at = offset + 0.03, col=red.1, cex=mtext.sign, font=1, adj=0, padj=1)


mtext(text=expression(phantom("@FRivia  ") * " http://ferzaninho" * phantom(".eu")),
      side=1, line=-1, outer=T, at = 1 - offset - 0.02, col=dark.color, cex=mtext.sign, font=1, adj=1, padj=1)

mtext(text=expression(phantom("@FRivia   http://ferzaninho") * ".eu"),
      side=1, line=-1, outer=T, at = 1 - offset - 0.02, col=red.1, cex=mtext.sign, font=1, adj=1, padj=1)

mtext(text=expression("@FRivia  " * phantom(" http://ferzaninho")),
      side=1, line=-1, outer=T, at = 1 - offset - 0.02, col=blue.twitter, cex=mtext.sign,font=1, adj=1, padj=1)

#custom fonts and icons
install.packages(
  c("extrafont", "sysfonts", "showtext"),
  repos = "https://cloud.r-project.org"
)

library(extrafont)
library(sysfonts)
library(showtext)

font_add_google('Quattrocento')
font_add_google('Quattrocento Sans')
font_families()

showtext_auto()
showtext_opts(dpi = 96)


#country flags
flag_folder <- file.path("flags", "197373-countrys-flags", "png")
dir.create(flag_folder, recursive = TRUE, showWarnings = FALSE)

download.file(
  url = "https://flagcdn.com/w320/al.png",
  destfile = file.path(flag_folder, "albania.png"),
  mode = "wb"
)

temp.flag <- png::readPNG(file.path(flag_folder, "albania.png"))

dim(temp.flag)


#matching flags
addImg <- function(obj, x = NULL, y = NULL,
                   width = NULL, interpolate = TRUE) {

  if (is.null(x) || is.null(y) || is.null(width)) {
    stop("Must provide args 'x', 'y', and 'width'")
  }

  USR <- par("usr")
  PIN <- par("pin")
  DIM <- dim(obj)

  ARp <- DIM[1] / DIM[2]
  WIDi <- width / (USR[2] - USR[1]) * PIN[1]
  HETi <- WIDi * ARp
  HEIu <- HETi / PIN[2] * (USR[4] - USR[3])

  rasterImage(
    image = obj,
    xleft = x - width / 2,
    xright = x + width / 2,
    ybottom = y - HEIu / 2,
    ytop = y + HEIu / 2,
    interpolate = interpolate
  )
}

grDevices::dev.off()
session_info <- capture.output(sessionInfo())
session_info <- sub("[[:space:]]+$", "", session_info)
writeLines(session_info, file.path("output", "session-info.txt"))
