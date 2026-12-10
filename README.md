# codex-emash

面向终端 Emacs 的 Codex 客户端，使用 [emash-core](https://github.com/pandaye/emash-core) 的聊天界面和 [acp.el](https://github.com/xenodium/acp.el) 的 JSON-RPC 传输。

需要 Emacs 29.1 或更高版本。下面的 `use-package :vc` 安装示例适用于支持该选项的 Emacs。

## 启动

安装 [Codex ACP 适配器](https://github.com/agentclientprotocol/codex-acp)，确保 Emacs 的 `exec-path` 能找到 `codex-acp`。首次使用时可在终端运行 `codex login` 登录。

```sh
npm install -g @agentclientprotocol/codex-acp
codex login
```

把以下配置加到 Emacs 初始化文件。请启用包含 `acp` 的包源，例如 MELPA。

```elisp
(use-package emash-core
  :vc (:url "https://github.com/pandaye/emash-core.git" :branch "main" :rev "main"))

(use-package codex-emash
  :vc (:url "https://github.com/pandaye/codex-emash.git" :branch "main" :rev "main")
  :after emash-core
  :commands (codex-emash codex-emash-new-session codex-emash-open-session
             codex-emash-usage codex-emash-reload codex-emash-disconnect))
```

重启 Emacs 后，运行 `M-x codex-emash` 查看会话或 `M-x codex-emash-new-session` 在当前项目新建会话。给新建命令加 `C-u` 可指定工作目录。若适配器装在其他位置，用 `M-x customize-option RET codex-emash-command RET` 设置可执行文件路径和参数。

## 按键

- 会话列表中按 `RET` 恢复会话，`c` 新建，`u` 查看用量，`g` 刷新。有下一页时用 `m` 加载。
- 聊天中按 `C-c C-c` 发送文本，`C-c C-b` 取消当前轮次，`C-c C-a` 审阅等待确认的权限请求，`C-c C-l` 打开会话列表。
- 按 `C-c C-m`、`C-c C-e`、`C-c C-p` 选择适配器提供的模型、推理强度和权限模式。
- 聊天状态栏显示适配器报告的当前模型和推理强度。
- 聊天缓冲区命名为 `codex: 会话标题`，在 Codex 更新标题后同步重命名。
- `M-x codex-emash-reload` 重新加载插件、emash-core 和当前会话历史，保留输入框草稿。`C-c C-r` 重新加载当前会话历史。
- `M-x codex-emash-disconnect` 关闭当前连接并保留缓冲区。

## 查看账号用量

`M-x codex-emash-usage` 或聊天中的 `C-c C-u` 打开额度面板。每个额度窗口用彩色进度条显示剩余百分比，重置时间显示在下方，按 `g` 刷新。命令通过已登录的 `codex app-server` 读取额度，无需打开聊天会话。若 Emacs 找不到 `codex`，可通过 `M-x customize-option RET codex-emash-usage-command RET` 指定路径。

## 本地验证

安装 `emash-core`、`acp` 和 Python 3 后，在仓库根目录运行 `scripts/verify.sh`。若依赖装在其他目录，可设置 `EMASH_CORE_DIR` 和 `ACP_DIR`。测试通过本地标准输入输出进程模拟 Codex，无需登录或联网。
