TrapezoidScore <- function(value,x1,x2,x3,x4){
  epsilon = 0.00001
  if (value < x2){
    m = 1/(x2 - x1 + epsilon)
    b = - x1/(x2 - x1 + epsilon)
    score = m * value + b
  }else if (x2 <= value && value <= x3){
    score = 1
  }else{
    m = -1/(x4-x3 + epsilon)
    b = 1 + x3/(x4-x3 + epsilon)
    score = m * value + b
  }
  if (score < 0) score = 0
  if (score > 1) score = 1
  return (score)
}