# 第一步：删除锁文件
unlink("/cloud/lib/x86_64-pc-linux-gnu-library/4.5/00LOCK-sf", recursive = TRUE)

# 第二步：重新安装
remotes::install_github("r-spatial/sf", upgrade = "never")
