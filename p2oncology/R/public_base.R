#library(jsonlite)
#library(dplyr)
#' @import jsonlite
#' @import dplyr

#' @import clinfun
#' @import mvtnorm


debug_test = FALSE
#debug_test = TRUE

str2num <- function(str)
{
  if (toupper(str) == 'NA') {
    return(NA)
  }
  str2 = unlist(strsplit(str, ","))
  out = rep(0, length(str2))
  for (i in 1:length(str2)) {
    tmp = unlist(strsplit(str2[i], "/"))
    if (length(tmp) == 1) {
      tmp = unlist(strsplit(str2[i], ":"))
    }
    if (length(tmp) == 2) {
      out[i] = as.numeric(tmp[1]) / as.numeric(tmp[2])
    } else {
      out[i] = tmp
    }
  }
  return(as.numeric(out))
}

isEqualZero <- function(num)
{
  return(abs(num) <= 1e-15)
}

num2format2 <- function(num)
{
  if (!is.numeric(num) || sum(is.na(num)) > 0 ||
      sum(num == trunc(num)) == length(num)) {
    return(num)
  }
  buf = sprintf("%.6f", num)
  if (is.matrix(num)) {
    return(matrix(buf, nrow = nrow(num), ncol = ncol(num)))
  }
  return(buf)
}

#保留小数规则：如果没有超过6位小数，原样输出；超过了，按四舍五入留六位小数。
num2formatPublic <- function(elem)
{
  str = sprintf("%.6f", elem)
  #去掉str小数点后面多余的0
  tmp = unlist(strsplit(str, ".", fixed = TRUE))
  if (length(tmp) > 1) {
    len = nchar(tmp[2])
    start = len
    while (start > 0) {
      if (substr(tmp[2], start, start) == '0') {
        start = start - 1
        next
      }
      break
    }
    if (start > 0) {
      str = paste0(tmp[1], '.', substr(tmp[2], 1, start))
    } else {
      str = tmp[1]
    }
  }
  return(str)
}

num2format <- function(num)
{
  buf = num
  for(i in 1:length(num)) {
    if(is.numeric(num[i])) {
      buf[i] = num2formatPublic(num[i])
    }
  }
  return(buf)
}

num2formatBy2Dim <- function(num)
{
  buf = num
  for(i in 1:nrow(num)) {
    for(j in 1:ncol(num)) {
      elem = suppressWarnings(as.numeric(num[i, j]))
      if(!is.na(elem)) {
        buf[i, j] = num2formatPublic(elem)
      }
    }
  }
  return(buf)
}

#print(num2format(c(2,3,4)))
#print(num2format(c(-2,-3,-4)))
#print(num2format(c(-2,3,4)))
#print(num2format(c(-2.1,3,4)))
#print(num2format(c(2.1,3,4)))
#print(num2format(4e-7))

doExecR <- function(data, test, func_doSubmit)
{
  if (debug_test) {
    #set.seed(19870)
    op <- options(digits.secs = 3)  # accurate to milliseconds
    print(paste0("Start                        time:", Sys.time()), quote=FALSE)
  }

  if (!debug_test) {
    str = gsub(pattern = '##', replacement = '"', x = data)
  } else {
    str = data
  }
  input=fromJSON(str)
  #print(paste0("pageType:",input$pageType))
  #print(paste0("pageDist:",input$pageDist))
  #print(paste0("pageCal:",input$pageCal))

  tryCatch({
    result = func_doSubmit(input)

  }, error = function(e) {
    print(paste0('Error message:', e$message))
    quit(save = 'no', status = 1)
  })

  if (!is.null(result)) {
    print(toJSON(result))
  } else {
    print("Error input parameter issues.")
    if (!debug_test) q(status=99)
  }
  if (debug_test) {
    print(paste0("End                          time:", Sys.time()), quote=FALSE)
    options(op)
  }
}

isWindow <- function()
{
  return(substr(utils::osVersion,1,7)=="Windows")
}

getCurSystemTime <- function()
{
    return(Sys.time())
}

#print(getCurSystemTime())

PRINT <- function(info) {
  if (debug_test) {
    print(info, quote=FALSE)
  }
}

