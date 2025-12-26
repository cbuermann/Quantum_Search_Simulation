# Assignment: Quantum Search
# Author: Alex Buermann 

library("QuantumOps")

n <- 2  # number of input qbits
m <- 1  # workspace qbit

solution <- 2  # f(x) = 1 only for x = 2 (|10>)

# Classical oracle function
f <- function(x){
  if(x == solution) return(1)
  else return(0)
}

# Create Oracle
O <- Uf(f, n, m)

# Create G
G <- GroverDiffusion(n)
G_full <- tensor(G, diag(2^m))

q1 <- ket(1,0) # |0>
q2 <- ket(1,0) # |0>
q3 <- ket(0,1) # |1>

q1 <- H(q1) # H|0>
q2 <- H(q2) # H|0>
q3 <- H(q3) # H|1>

q_input <- tensor(q1, q2)
psi <- tensor(q_input, q3) # Create full 3 qbit state

max_iter <- 6
for (k in 1:max_iter) {
  # Apply Oracle then Diffusion
  psi <- O %*% psi
  psi <- G_full %*% psi
  
  plotprobs(psi,color=c("Red", "Red", "Red", "Red", "Green", "Green", "Red", "Red"))
  dev.flush()  
  Sys.sleep(1.0)
  cat(sprintf("Iter %d complete\n", k))
}
