EX:1

v1=c(10,4,8,25,36,70)  
v2=c(20,9,5,25,35,50)  
print(v1)  
print(v2) 
print(v1[2])  
print(v1[ -2]) 
v2[2]=10  
print(v2)  
print(length(v1))   
s=v1+v2  
print(s) 
s1=v1 -v2  
print(s1) 
s2=v1*v2  
print(s2)  
s3=v1/v2  
print(s3) 
s4=sort(v1)  
print(s4) 
s6=sort(v2,decreasing =TRUE)  
print(s6) 
s5=c(v1,v2)  
print(s5) 
for(i in v1) + print(i) 
v2=NULL  
print(v2) 


EX:2

v1=1:10 
print(v1) 
v2=seq(10,20) 
print(v2) 
v3=seq(50,80,by=2) 
print(v3) 
v4=seq(80,50,by=-2) 
print(v4) 
v5=seq(10,20,length=6) 
print(v5) 
y=c(5,10,15,20) 
seq(1,10,along.with=y) 
v6=rep(3,4) 
print(v6) 
v7=rep(1:4,times=3) 
print(v7) 
v8=rep(1:2,each=2) 
print(v8) 
v9=rep(1:4,length=6) 
print(v9) 

EX:3

data=read.csv("C:\\Users\\commerce\\Desktop\\pg.csv")  
print(data)  
print(nrow(data))  
print(ncol(data))  
print(data$NAME)  
s=min(data$SALARY)  
print(s)   
s1=max(data$SALARY)  
print(s1)  
s2=subset(data,SALARY==s1)  
print(s2) 
s3=subset(data,SALARY>15000 & DEPT=='IT') 
print(s3) 
s4=tapply(data$SALARY,data$DEPT,mean)  
print(s4)  
name=data$NAME  
write.csv(name,"output.csv")  
newdata=read.csv("output.csv")  
print(newdata)  
name=data$NAME  
write.csv(name,"output.csv",row.names=FALSE)  
newdata=read.csv("output.csv")  
print(newdata) 

EX:4

m1=matrix(c(23,56,78,11,45,62,99,34,81),3,3)  
print(m1)  
m2=matrix(c(78,56,34,65,88,76,62,49,50),3,3)  
print(m2) 
s1=m1[2,3]  
print(s1) 
s2=m1[2,]  
print(s2) 
s3=m1[,3]  
print(s3) 
m1[2,1]=15  
print(m1) 
m1[m1==11]=18  
print(m1) 
t(m1)  
s4=rbind(m1,c(33,25,71))  
print(s4)  
s5=cbind(m1,c(51,29,11))  
print(s5) 
s6=m1+m2  
print(s6) 
s7=m1 -m2  
print(s7) 
s8=m1*m2  
print(s8) 
s9=m1/m2  
print(s9)  
s10=diag(5,3,3)  
print(s10) 
det(m1) 
solve(m1) 

Ex: 5

empid=c(1,2,3,4) 
empname=c('Moni','Asha','Anusha','Vaishu') 
numofemp=4 
a=list(c(1,3,4),6,10) 
list1=list(empid,empname,numofemp) 
print(a) 
print(list1) 
list2=list("id"=empid,"name"=empname,"totalstaff"=numofemp) 
print(list2) 
print(list2$name) 
print(list1[1])
print(list2[[2]][3]) 
list2$totalstaff=5 
print(list2) 
list2[[2]][3]="Anu" 
print(list2) 
list3=c(list2,a) 
print(list3) 
append(list2,45) 
list4=list2[-3] 
print(list4) 
list5=unlist(list4) 
print(list5) 


EX: 6

val <- function(num1, num2, choice) {
  if (choice == "1") {
    result <- num1 + num2
  } else if (choice == "2") {
    result <- num1 - num2
  } else if (choice == "3") {
    result <- num1 * num2
  } else if (choice == "4") {
    if (num2 != 0) {
      result <- num1 / num2
    } else {
      return("Error: Division by zero")
    }
  } else {
    return("Error: Invalid operator")
  }
  
  output <- switch(choice,
                   "1" = paste("Addition:", result),
                   "2" = paste("Subtraction:", result),
                   "3" = paste("Multiplication:", result),
                   "4" = paste("Division:", result))
  
  return(output)
}

num1 <- 25
num2 <- 15
choice <- "2"
cat(val(num1, num2, choice))



EX: 7

7th Program
# Load dataset
data(mtcars)

# 1. Scatter plot: mpg vs hp
plot(mtcars$hp, mtcars$mpg,
     main = "Scatter Plot: Horsepower vs MPG",
     xlab = "Horsepower",
     ylab = "Miles per Gallon",
     col = "darkgreen",
     pch = 19)

# 2. Line plot: mpg values by car index
plot(mtcars$mpg,
     type = "l",
     main = "Line Plot: MPG of Cars",
     xlab = "Car Index",
     ylab = "Miles per Gallon",
     col = "blue",
     lwd = 2)

# 3. Box plot: mpg by number of cylinders
boxplot(mpg ~ cyl, data = mtcars,
        main = "Box Plot: MPG by Cylinders",
        xlab = "Number of Cylinders",
        ylab = "Miles per Gallon",
        col = c("orange", "lightblue", "pink"))



EX: 8

# Load dataset
data(mtcars)

# 1. Line Chart: Average mpg by number of cylinders
avg_mpg <- tapply(mtcars$mpg, mtcars$cyl, mean)
plot(names(avg_mpg), avg_mpg, type = "o", 
     col = "blue", lwd = 2,
     xlab = "Number of Cylinders", 
     ylab = "Average MPG",
     main = "Line Chart: Avg MPG by Cylinders")

# 2. Pie Chart: Count of cars by number of gears
gear_counts <- table(mtcars$gear)
pie(gear_counts,
    main = "Pie Chart: Car Counts by Gears", 
    col = rainbow(length(gear_counts)))

# 3. Bubble Chart: mpg vs wt with bubble size proportional to hp
symbols(mtcars$wt,
        mtcars$mpg,
        circles = mtcars$hp / 50,  # scale bubbles
        inches = 0.4,
        bg = "lightgreen",
        fg = "darkgreen",
        xlab = "Weight",
        ylab = "MPG",
        main = "Bubble Chart: MPG vs Weight (bubble = HP)")

        

EX: 9

9th program:

#Scatter plot
data(iris)
pairs(iris[1:4],
col=as.integer(iris$Species),
pch=18,
main="Scatter plot Matrix for Iris Dataset"
)
 
#box plot
boxplot(Sepal.Length ~ Species, data = iris,
main = "Boxplot of Sepal Length by Species",
xlab = "Species",
ylab = "Sepal Length",
col = c("lightblue", "lightgreen", "lightpink"))



EX:10


data(mtcars)
hist(mtcars$mpg,
     main = "Histogram of MPG",
     xlab = "Miles per Gallon",
     col = "lightblue",
     border = "darkblue")
qqnorm(mtcars$mpg,
       main = "QQ Plot of MPG")
qqline(mtcars$mpg, col = "red", lwd = 2)
x <- seq(min(mtcars$wt), max(mtcars$wt), length = 20)
y <- seq(min(mtcars$hp), max(mtcars$hp), length = 20)
z <- outer(x, y, function(w, h) 30 - 5*w - 0.02*h)  # Simple function of weight & hp

persp(x, y, z,
      xlab = "Weight",
      ylab = "Horsepower",
      zlab = "MPG",
      main = "Perspective Plot",
      col = "lightgreen",
      theta = 30, phi = 20)


contour(x, y, z,
        xlab = "Weight",
        ylab = "Horsepower",
        main = "Contour Plot",
        col = "blue")


