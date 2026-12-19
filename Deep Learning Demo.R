#install.packages("torch")
install.packages("torch")
#install.packages("luz")
install.packages("luz")
#install.packages("torchvision")
install.packages("torchvision")


#library
library(torch)
library(luz)
library(torchvision)

# Function to transform images to tensor data structures
transform<- function(x) {
  transform_to_tensor(x)
}
#tensors are data structures designed for deep learning--multidimension array

train_ds<- cifar100_dataset(root="./", train = TRUE, download = TRUE, transform = transform)
test_ds<- cifar100_dataset(root="./", train =FALSE, transform = transform)

str(train_ds[1])
length(train_ds)
length(test_ds)

#fine_label_names.txt contains 100 category names
labels<- read.table("fine_label_names.txt")
labels<- labels$V1
labels[1:100]

cat.indx <- sapply(1:25, function(x) train_ds[x][[2]])
matrix(labels[cat.indx],5,5, byrow=TRUE)
