# 저장소 최상위에서 Rscript replay.R 실행. 대화형 원본 두 파일은 수정하지 않는다.
simulate <- function(file, years = 20L) {
  sim <- new.env(parent = baseenv())
  sim$help <- sim$print <- sim$scan <- function(...) invisible(NULL)
  points <- list()
  sim$barplot <- function(height, ...) {
    points[[length(points) + 1L]] <<- c(year = sim$year, unname(height))
    if (sim$year >= years) stop(structure(list(message="end"),class=c("end_of_run","error","condition")))
  }
  tryCatch(eval(parse(file = file, encoding = "UTF-8"), envir = sim),
           end_of_run = function(e) NULL)
  stopifnot(length(points) == years + 1L)
  do.call(rbind, points)
}
v1 <- simulate("v1/simulation.R")
v2 <- simulate("v2/simulation.R")[, c(1,3:5)] # 양 끝의 고정값 1은 경계 조건
colnames(v1) <- c("year","producer","consumer_1","consumer_2","consumer_3")
colnames(v2) <- c("year","producer","consumer_1","consumer_2")
stopifnot(all(is.finite(v1)), all(is.finite(v2)), all(v1[,1] == 0:20), all(v2[,1] == 0:20))
dir.create("results", showWarnings=FALSE)
write.csv(v1,"results/v1.csv",row.names=FALSE)
write.csv(v2,"results/v2.csv",row.names=FALSE)

