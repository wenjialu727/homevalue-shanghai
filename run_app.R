# 本地启动原型系统（固定端口与主机，便于验收脚本复用）
shiny::runApp("app", port = 8787, host = "127.0.0.1", launch.browser = FALSE)
