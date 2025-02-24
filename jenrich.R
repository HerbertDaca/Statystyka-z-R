vector = c(0,1)

for (i in 1:48) {
  vector = c(vector, vector[length(vector) - 1] + vector[length(vector)])
}

print(vector)
