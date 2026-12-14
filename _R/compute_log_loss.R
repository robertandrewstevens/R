# from "Machine Learning with the Experts: School Budgets" DataCamp course

# Python

# def compute_log_loss(predicted, actual, eps=1e-14):
#   # skipped retyping function description (long)
#   
#   predicted = np.clip(predicted, esp, 1 - eps) # avoid 0
#   loss = -1*np.mean(actual*np.log(predicted) + (1 - actual)*np.log(1 - predicted))
#   
#   return loss

  
# R
  
compute_log_loss <- function(predicted, actual, eps = 1e-14) {
    predicted <- ifelse(predicted < eps, esp, predicted) # avoid 0
    predicted <- ifelse(predicted > 1 - eps, 1 - esp, predicted) # avoid 1
    loss <- -1*mean(actual*log(predicted) + (1 - actual)*log(1 - predicted), na.rm = TRUE)
    loss
}
    
compute_log_loss(predicted=0.9, actual=0) # 2.30...
compute_log_loss(predicted=0.5, actual=1) # 0.69...	
  
compute_log_loss(predicted=0.85, actual=1) # 0.162...
compute_log_loss(predicted=0.99, actual=0) # 4.605...
compute_log_loss(predicted=0.51, actual=0) # 0.713...
