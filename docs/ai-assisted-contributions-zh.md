<!--
Licensed to the Apache Software Foundation (ASF) under one or more
contributor license agreements. See the NOTICE file distributed with
this work for additional information regarding copyright ownership.
The ASF licenses this file to You under the Apache License, Version 2.0
(the "License"); you may not use this file except in compliance with
the License. You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->
# AI 辅助贡献规范（AI-Assisted, Human-Driven）

[English](ai-assisted-contributions.md)

本仓库不禁止使用 AI 工具（如 Claude、Cursor、Copilot 等），但我们坚持 **「AI 辅助，人类驱动（AI-Assisted, Human-Driven）」** 的底线。

AI 极大地降低了生成代码的成本，却成倍增加了 Maintainer 的评审负担。**维护者的时间远比生成一段代码的成本更宝贵。** 因此，所有验证、理解和兜底的责任必须完全由贡献者本人承担，而不是转嫁给社区和 Maintainer。

本规范与[贡献者指南](https://shenyu.apache.org/community/contributor-guide/)、[`issue-spec/project/workflow.md`](../issue-spec/project/workflow.md) 中的 IssueSpec 规则以及 [`AGENTS.md`](../AGENTS.md) 中的署名规则配合使用。中文版与英文版不一致时，以英文版为准。

## 0. 适用范围

- 本规范适用于本仓库的 Issue、PR、commit 和评审评论。
- 「AI 辅助」指生成式工具产出或实质性影响了代码、测试、配置、文档、Issue 或 PR 描述、评审回复，或改动所依据的分析；也包括用贡献者账号执行命令、提交 Issue 和 PR 的 agent。
- 用哪个账号提交 Issue 或 PR，就由该账号的主人负责，不论内容是本人写的还是 agent 写的。

## 1. 强制披露原则（Mandatory Disclosure）

- **如实声明**：任何在构思、编码、测试或撰写描述过程中使用了 AI 工具的 Issue 或 PR，**必须在模板中明确声明**，并简述 AI 参与的具体范围。
  - PR 使用 `AGENTS.md` 中定义的字段：`Submitted-By`、`AI-Assisted`、`Coding-Agent`、`Model` 以及 **Agent context** 小节；agent 创建的 commit 带 `Coding-Agent` 和 `Model` trailer。
  - Issue 使用 Issue 表单中的「AI assistance」字段。
- **拒绝隐瞒**：隐瞒 AI 使用情况、试图将未经验证的 AI 生成代码伪装成人工编写提交的行为，一经发现将直接关闭，并视情节严重程度限制后续贡献权限。
- **法律责任**：遵守 [ASF 生成式工具指南](https://www.apache.org/legal/generative-tooling.html)。贡献者自行确认所用工具的使用条款允许按 Apache License 2.0 贡献其产出，并披露产出中包含的第三方材料；如事后发现产出复制了许可证不兼容的代码，需告知 PMC 和 `legal-private@apache.org`。

## 2. Issue 提交：严禁「云报错」，必须本地验证

- **本地真实复现**：所有 Bug 报告必须基于你在本地环境的真实运行结果。禁止将代码喂给 AI 扫描后，直接把 AI 猜测的「潜在 Bug」或空泛的架构建议搬运成 Issue。
- **完整现场证据**：必须附带最小复现步骤、本地环境信息（ShenYu 版本或 commit、JDK、操作系统，以及涉及的数据库、同步和注册通道）以及**真实的本地报错日志或堆栈**。
- **难以触发的缺陷**：对于竞态、边界条件、异常路径等难以端到端触发的问题，可以提供基于指定 commit 的最小失败测试或测试工具，并附上真实运行输出。单纯读代码（无论人读还是 AI 读）本身不构成证据。
- **一个 Issue 只说一个问题，禁止批量提交**：提交前先搜索 open 和 closed 的 Issue 以及 open 的 PR。扫描工具或 AI 审计得出的一批发现，不要逐条开 Issue；开一个讨论列出来，由维护者决定哪些值得单独开 Issue。
- **安全问题一律不得公开提交**：按 [`SECURITY.md`](../SECURITY.md) 发送到 `security@apache.org`，提交前先对照 [`SECURITY_MODEL.md`](../SECURITY_MODEL.md) 确认是否属于漏洞范围。AI 工具发现的安全问题同样适用。
- **功能需求**要写清具体的用户问题和期望行为，而不是 AI 生成的设计长文。

## 3. PR 提交：以人为中心，眼见为实

提交 PR 代表你以个人名义为这批代码背书。所有 PR 必须满足以下硬性要求：

- **动手之前**：确认 Issue 没有被认领、也没有 open 的 PR。已被认领的工作不要再开竞争 PR，有新证据请在 Issue 下评论。新功能和契约变更需要按 IssueSpec 规则先取得维护者同意。
- **前端修改必须附带视觉凭证**：提供**修改前后的对比截图或录屏（GIF/Video）**，直观证明 UI 与交互符合预期，且浏览器控制台无新增报错。
- **后端修改必须附带运行日志**：提供**本地单测/集成测试通过的真实输出**（至少包括 Maven wrapper 命令和 Surefire 汇总，完整日志放进折叠的 `<details>` 或作为附件），或关键接口的实际请求/响应日志，证明改动在本地已跑通。
  - 基于 Docker 的 `shenyu-integrated-test` 和 `shenyu-e2e` 套件，可以提供你 fork 上通过的 Actions 运行链接。
  - 不得粘贴不是你自己跑出来的输出。声称的结果必须能用你列出的命令复现；编译通过或 `-DskipTests` 构建不算跑过测试。
- **人工逐行自审与全程参与**：
  - 提交前必须亲自通读每一行 `git diff`。**如果你无法用自己的语言解释某段代码为什么这样写、边界条件是什么，请不要提交它。**
  - Code Review 是人与人的沟通。面对评审意见，必须由本人理解并回应，**严禁将 Maintainer 的评论直接丢给 AI 生成敷衍回复或盲目套用 AI 的二次修改**。

## 4. 工程基建红线：严禁擅动 `.github/` 流水线

- **严禁夹带修改**：任何功能、修复或文档类 PR，**一律禁止修改 `.github/` 目录下的任何文件**（包括 Workflows、Actions、模板、`CODEOWNERS` 等）。
- **严禁绕过检查**：CI 报错时只能修复代码本身。**严禁为了「让 CI 变绿」而修改流水线配置、注释或 `@Disabled` 测试用例、放宽断言、调低覆盖率或关闭 Lint 规则**。这同样适用于 `.github/` 以外的检查配置：`script/shenyu_checkstyle*.xml`、`.licenserc.yaml`、`pom.xml` 中的 RAT 和 JaCoCo 配置，以及 IssueSpec 策略脚本。AI 极易做出此类越权改动，提交前务必排查。
- **先讨论，后改动**：如确需修复或优化 CI/CD 流水线，必须先开 Issue 说明方案，经 Maintainer 明确同意后，再单独提交 PR 并附带验证通过的 Actions 运行链接。
- Committer 经正常评审的基建改动和自动依赖更新不受此限。

## 5. 执行机制（Zero Tolerance）

为了保护维护者的精力、维持仓库的长期健康，出现以下任意情况，Maintainer 有权**直接关闭（Close）PR/Issue，且无义务提供详细解释**：

1. 未在本地运行验证、甚至无法通过基础编译或测试的「AI 垃圾内容（AI Slop）」。
2. 缺少必要的前端截图或后端验证日志，或伪造日志与测试结果。
3. 未经事先同意，擅自修改 `.github/` 流水线或试图弱化 CI 检查。
4. 在 Review 过程中无法解释核心逻辑，或持续使用 AI 机械回复。

为了让处理既省力又一致，关闭时由维护者打上以下标签之一，并附一行评论指向所违反的条款：

| 标签 | 适用情形 |
| --- | --- |
| `policy: unverified-ai` | 第 1、4 种情形 |
| `policy: missing-evidence` | 第 2 种情形；补齐证据后可以重新打开 |
| `policy: ci-change` | 第 3 种情形 |

**对于屡次违反上述规则、恶意刷 PR 或试图绕过安全/质量检查的账号，本仓库将依据 [ASF 行为准则](https://www.apache.org/foundation/policies/conduct.html)直接采取封禁（Block）措施**；PMC 可请求 ASF Infra 在组织层面封禁。

## 6. 给 coding agent 的规则

coding agent 直接遵守以下规则，`AGENTS.md` 中也会重复列出：

- 除非任务本身就是已获同意的 CI 改动，否则不得修改 `.github/` 或弱化任何检查。
- 声称跑过的检查必须真的跑过，并粘贴真实输出；不得编造日志、堆栈、测试结果或性能数据。
- 不得根据代码扫描结果提交 Issue，不得批量提交。
- 开始处理某个 Issue 之前，先确认它没有被认领。
- 贡献者本人阅读并同意之前，不得代其发布评审回复或推送后续修改。
