# Ensure the FrF2 package is installed and loaded
install.packages("FrF2")
library(FrF2)

# Define the names of the features
feature_names <- c("Garage", "SolarRoof", "WalkInCloset", "Pool", 
                   "Patio", "LargeYard", "ModernKitchen", 
                   "Fireplace", "HardwoodFloors", "EnergyEfficientWindows")

# Generate the fractional factorial design
design <- FrF2(16, nfactors=10, factor.names=feature_names, randomize = TRUE)

# Print the design
print(design)
