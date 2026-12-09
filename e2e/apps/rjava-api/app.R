# rJava's API in the browser: types, arrays, fields, exceptions, reflection,
# collections and files, each compared with what rJava gives on a desktop JVM.
library(shiny)
library(rJava)
source("check.R")

.jinit()

setClass("Holder", representation(ref = "jobjRef"))

run_checks <- function() {
  map <- .jnew("java/util/HashMap")
  c(
    check("string", .jcall(.jnew("java/lang/String", "abc"), "S", "toUpperCase"), "ABC"),
    check("unicode", .jcall(.jnew("java/lang/StringBuilder", "héllo ✓"), "Ljava/lang/StringBuilder;", "reverse")$toString(),
          "✓ olléh"),
    check("long-result", .jcall("java/lang/Long", "J", "parseLong", "9007199254740"), 9007199254740),
    check("jlong", .jcall("java/lang/Long", "S", "toString", .jlong(42)), "42"),
    check("jshort", .jcall("java/lang/Short", "S", "toString", .jshort(7)), "7"),
    check("jbyte", .jcall("java/lang/Byte", "S", "toString", .jbyte(3)), "3"),
    check("jfloat", .jcall("java/lang/Float", "S", "toString", .jfloat(1.5)), "1.5"),
    check("jchar", .jcall("java/lang/Character", "Z", "isLetter", .jchar(utf8ToInt("a"))), TRUE),
    check("nan", .jcall("java/lang/Double", "Z", "isNaN", NaN), TRUE),
    check("byte-array", .jcall(.jnew("java/lang/String", "hé"), "[B", "getBytes", "UTF-8"), as.raw(c(0x68, 0xc3, 0xa9))),
    check("raw-arg", .jnew("java/lang/String", charToRaw("hi"), "UTF-8")$toString(), "hi"),
    check("int-array", .jcall("java/util/Arrays", "S", "toString", .jarray(1:3)), "[1, 2, 3]"),
    check("array-2d", .jcall("java/util/Arrays", "S", "deepToString",
                             .jcast(.jarray(list(.jarray(c(1, 2)), .jarray(c(3, 4))), "[D"), "[Ljava/lang/Object;")),
          "[[1.0, 2.0], [3.0, 4.0]]"),
    check("matrix-result", .jcall("java/util/Arrays", "[[D", "copyOf",
                                  .jcast(.jarray(list(.jarray(c(1, 2)), .jarray(c(3, 4))), "[D"), "[Ljava/lang/Object;"), 2L,
                                  simplify = TRUE),
          matrix(c(1, 3, 2, 4), 2)),
    check("list", {
      al <- .jnew("java/util/ArrayList")
      al$add("a"); al$add("b")
      c(al$size(), length(.jcall(al, "[Ljava/lang/Object;", "toArray")))
    }, c(2L, 2L)),
    check("map", {
      map$put("k", "v")
      c(.jcall(map, "Ljava/lang/Object;", "get", "k")$toString(), is.jnull(.jcall(map, "Ljava/lang/Object;", "get", "nope")))
    }, c("v", "TRUE")),
    check("static-field", J("java.lang.Integer")$MAX_VALUE, 2147483647L),
    check("jfield", .jfield("java/lang/Integer", "I", "SIZE"), 32L),
    check("set-field", {
      p <- .jnew("java/awt/Point", 1L, 2L)
      p$x <- 5L
      .jfield(p, "y") <- 9L
      c(.jfield(p, "I", "x"), .jfield(p, "I", "y"))
    }, c(5L, 9L)),
    check("exception-class", tryCatch(J("java.lang.Integer")$parseInt("x"),
                                      NumberFormatException = function(e) .jcall(e$jobj, "S", "getMessage")),
          "For input string: \"x\""),
    check("check-false", {
      .jcall("java/lang/Integer", "I", "parseInt", "x", check = FALSE)
      ex <- .jgetEx(clear = TRUE)
      c(.jclass(ex), is.null(.jgetEx()))
    }, c("java.lang.NumberFormatException", "TRUE")),
    check("instanceof", .jnew("java/util/ArrayList") %instanceof% "java.util.List", TRUE),
    check("jinherits", .jinherits(.jnew("java/util/ArrayList"), "java/util/Collection"), TRUE),
    check("jmethods", any(grepl("toUpperCase", .jmethods("java/lang/String"))), TRUE),
    check("jconstructors", any(grepl("StringBuilder\\(java.lang.String\\)", .jconstructors("java/lang/StringBuilder"))), TRUE),
    check("jfindClass", .jcall(.jfindClass("java.lang.String"), "S", "getName"), "java.lang.String"),
    check("class-new", J("java.lang.StringBuilder")$new("x")$append("y")$toString(), "xy"),
    check("s4-slot", is(new("Holder", ref = .jnew("java/lang/Object"))@ref, "jobjRef"), TRUE),
    check("jsimplify", .jsimplify(.jcall(.jnew("java/lang/String", "s"), "Ljava/lang/Object;", "toString")), "s"),
    check("system-property", is.character(J("java.lang.System")$getProperty("java.version")), TRUE),
    check("file-r-to-java", {
      f <- tempfile(fileext = ".txt")
      writeLines(c("first", "second"), f)
      br <- .jnew("java/io/BufferedReader", .jcast(.jnew("java/io/FileReader", f), "java/io/Reader"))
      on.exit(br$close())
      c(br$readLine(), br$readLine())
    }, c("first", "second")),
    check("file-java-to-r", {
      out <- tempfile(fileext = ".txt")
      fw <- .jnew("java/io/FileWriter", out)
      fw$write("from java")
      fw$close()
      readLines(out, warn = FALSE)
    }, "from java"),
    check("relative-file", {
      writeLines("rel", "rel.txt")
      .jnew("java/io/File", "rel.txt")$length()
    }, 4)
  )
}

ui <- fluidPage(
  titlePanel("rJava API"),
  verbatimTextOutput("state")
)

server <- function(input, output, session) {
  output$state <- renderText(paste(run_checks(), collapse = "\n"))
}

shinyApp(ui, server)
