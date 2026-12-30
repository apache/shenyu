# MCP Tool 配置示例大全

本文档基于 **shenyu-examples-http** 项目中的真实接口，提供了 Shenyu MCP Server Plugin 的各种工具配置示例，涵盖不同的 HTTP 请求方法、参数类型和配置方式。

## SDK 版本兼容性

本插件基于以下 SDK 版本开发和测试：

| 依赖 | 版本 |
|------|------|
| MCP SDK (io.modelcontextprotocol.sdk:mcp-bom) | 0.18.3 |
| Spring AI (org.springframework.ai:spring-ai-bom) | 1.1.8 |
| Spring Boot | 3.5.16 |

### 支持的协议

- **SSE (Server-Sent Events)**: `/sse` 端点，支持长连接会话
- **Streamable HTTP**: 统一端点，支持 GET (SSE 流) 和 POST (消息) 请求

### 已知限制

1. **Session 管理**：工具回调通过公开的 `McpSyncServerExchange.sessionId()` 获取会话 ID。只有显式访问旧版会话对象时才依赖 SDK 私有字段反射。
2. **工具调用超时**: 默认 60 秒，可通过 `requestTemplate.timeout` 配置
3. **CORS 支持**: 通过 `shenyu.cross.allowedHeaders` 配置允许的请求头

### 请求体编码

对于 POST、PUT、PATCH 等带请求体的方法，`requestTemplate.headers` 中显式配置的 `Content-Type` 决定编码方式；未配置时默认使用 JSON，不沿用外层 MCP 请求的类型。

- `application/json` 和具体的 `+json` 类型：保留 JSON 序列化行为。没有正文参数时发送 `{}`。
- `application/x-www-form-urlencoded`：接受字符串、数字、布尔值和 `null`（空字段）；平面数组转换为同名重复字段。按配置的 charset 编码，未配置时使用 UTF-8。嵌套对象和嵌套数组不支持。
- `multipart/form-data`：普通标量作为文本部件，文件使用 `{"filename":"hello.txt","content":"aGVsbG8=","contentType":"text/plain"}`。数组生成同名重复部件。`filename` 和 `content` 必须是字符串，部件名和文件名不能为空，也不能包含换行、双引号或反斜杠；允许中文和普通空格；`content` 是标准 Base64，允许空字符串表示空文件，不接受 data URL。`contentType` 可省略，默认 `application/octet-stream`，必须是具体媒体类型。文件对象只允许这三个字段；其他嵌套对象或嵌套数组不支持。

- 其他具体媒体类型（如 `text/plain`、`application/xml`、`application/graphql` 和自定义类型）：保留原有透传行为，不增加表单或 multipart 编码。映射后的 JSON 对象仍序列化为 JSON 文本，不会自动转换为 XML 或 GraphQL；底层字符串请求体按原文写入。

multipart 的部件名取自正文映射后的字段名（例如 `file` 或 `files`），普通字符串不会被猜测为 Base64 文件。网关生成并替换 boundary，使请求头与实际正文一致；不要手工指定 boundary。无效 Base64、无效文件对象、非法名称及通配媒体类型会导致工具调用失败。form/multipart 正文必须是 JSON 对象，解析失败时抛出带说明的 `IllegalArgumentException`。

上传参数仍通过 JSON/Base64 传入并占用内存；这不是直接从客户端流式上传文件的接口。编码时每个文件解码一次，由 Spring 按部件输出，不拼接或整体缓存完整的 multipart 正文。

## 1. 简单 GET 请求示例

### 1.1 无参数 GET 请求
```json
{
  "name": "hello",
  "parameters": [],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/shenyu/client/hello\",\"method\":\"GET\",\"headers\":[],\"timeout\":30000},\"argsPosition\":{}}",
  "description": "Shenyu 客户端问候接口"
}
```

### 1.2 带参数的 GET 请求
```json
{
  "name": "hi",
  "parameters": [
    {
      "name": "name",
      "type": "string",
      "description": "用户名",
      "required": false
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/shenyu/client/hi\",\"method\":\"GET\",\"headers\":[],\"timeout\":30000,\"queryParams\":[{\"key\":\"name\",\"value\":\"${name}\"}]},\"argsPosition\":{\"name\":\"query\"}}",
  "description": "Shenyu 客户端带参数问候接口"
}
```

## 2. 用户相关 GET 请求示例

### 2.1 根据用户ID查找用户
```json
{
  "name": "findByUserId",
  "parameters": [
    {
      "name": "userId",
      "type": "string",
      "description": "用户ID",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/findByUserId\",\"method\":\"GET\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000,\"queryParams\":[{\"key\":\"userId\",\"value\":\"${userId}\"}]},\"argsPosition\":{\"userId\":\"query\"}}",
  "description": "根据用户ID查找用户信息"
}
```

### 2.2 根据用户ID和姓名查找用户
```json
{
  "name": "findByUserIdName",
  "parameters": [
    {
      "name": "userId",
      "type": "string",
      "description": "用户ID",
      "required": true
    },
    {
      "name": "name",
      "type": "string",
      "description": "用户姓名",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/findByUserIdName\",\"method\":\"GET\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000,\"queryParams\":[{\"key\":\"userId\",\"value\":\"${userId}\"},{\"key\":\"name\",\"value\":\"${name}\"}]},\"argsPosition\":{\"userId\":\"query\",\"name\":\"query\"}}",
  "description": "根据用户ID和姓名查找用户"
}
```

### 2.3 分页查找用户
```json
{
  "name": "findByPage",
  "parameters": [
    {
      "name": "keyword",
      "type": "string",
      "description": "搜索关键词",
      "required": false
    },
    {
      "name": "page",
      "type": "integer",
      "description": "页码",
      "required": false
    },
    {
      "name": "pageSize",
      "type": "integer",
      "description": "每页大小",
      "required": false
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/findByPage\",\"method\":\"GET\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000,\"queryParams\":[{\"key\":\"keyword\",\"value\":\"${keyword}\"},{\"key\":\"page\",\"value\":\"${page}\"},{\"key\":\"pageSize\",\"value\":\"${pageSize}\"}]},\"argsPosition\":{\"keyword\":\"query\",\"page\":\"query\",\"pageSize\":\"query\"}}",
  "description": "分页查找用户"
}
```

### 2.4 通过路径参数获取用户信息
```json
{
  "name": "getUserByPath",
  "parameters": [
    {
      "name": "id",
      "type": "string",
      "description": "用户ID",
      "required": true
    },
    {
      "name": "name",
      "type": "string",
      "description": "用户姓名",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/path/{{.id}}\",\"method\":\"GET\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000,\"queryParams\":[{\"key\":\"name\",\"value\":\"${name}\"}]},\"argsPosition\":{\"id\":\"path\",\"name\":\"query\"}}",
  "description": "通过路径参数获取用户信息"
}
```

## 3. POST 请求示例

### 3.1 用户支付接口
```json
{
  "name": "payment",
  "parameters": [
    {
      "name": "userId",
      "type": "string",
      "description": "用户ID",
      "required": true
    },
    {
      "name": "userName",
      "type": "string",
      "description": "用户姓名",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/payment\",\"method\":\"POST\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000,\"argsToJsonBody\":true},\"argsPosition\":{\"userId\":\"body\",\"userName\":\"body\"}}",
  "description": "用户支付接口"
}
```

### 3.2 WAF 通过测试
```json
{
  "name": "wafPass",
  "parameters": [],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/waf/pass\",\"method\":\"POST\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000},\"argsPosition\":{}}",
  "description": "WAF 通过测试"
}
```

### 3.3 Shenyu 客户端 POST 请求
```json
{
  "name": "postHi",
  "parameters": [
    {
      "name": "name",
      "type": "string",
      "description": "用户名",
      "required": false
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/shenyu/client/post/hi\",\"method\":\"POST\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/x-www-form-urlencoded\"}],\"timeout\":30000,\"argsToJsonBody\":true},\"argsPosition\":{\"name\":\"body\"}}",
  "description": "Shenyu 客户端 POST 问候接口"
}
```

工具调用参数：

```json
{
  "name": "Ada & Bob"
}
```

下游收到 `name=Ada+%26+Bob`，可按普通表单解析。

## 4. PUT 请求示例

### 4.1 更新用户信息
```json
{
  "name": "updateUser",
  "parameters": [
    {
      "name": "id",
      "type": "string",
      "description": "用户ID",
      "required": true
    },
    {
      "name": "userId",
      "type": "string",
      "description": "用户ID",
      "required": true
    },
    {
      "name": "userName",
      "type": "string",
      "description": "用户姓名",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/putPathBody/{{.id}}\",\"method\":\"PUT\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000,\"argsToJsonBody\":true},\"argsPosition\":{\"id\":\"path\",\"userId\":\"body\",\"userName\":\"body\"}}",
  "description": "更新用户信息"
}
```

## 5. 订单相关示例

### 5.1 保存订单
```json
{
  "name": "saveOrder",
  "parameters": [
    {
      "name": "id",
      "type": "string",
      "description": "订单ID",
      "required": true
    },
    {
      "name": "name",
      "type": "string",
      "description": "订单名称",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/order/save\",\"method\":\"POST\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000,\"argsToJsonBody\":true},\"argsPosition\":{\"id\":\"body\",\"name\":\"body\"}}",
  "description": "保存订单"
}
```

### 5.2 根据ID查找订单
```json
{
  "name": "findOrderById",
  "parameters": [
    {
      "name": "id",
      "type": "string",
      "description": "订单ID",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/order/findById\",\"method\":\"GET\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000,\"queryParams\":[{\"key\":\"id\",\"value\":\"${id}\"}]},\"argsPosition\":{\"id\":\"query\"}}",
  "description": "根据ID查找订单"
}
```

### 5.3 RESTful 风格订单查询
```json
{
  "name": "getOrderByPath",
  "parameters": [
    {
      "name": "id",
      "type": "string",
      "description": "订单ID",
      "required": true
    },
    {
      "name": "name",
      "type": "string",
      "description": "订单名称",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/order/path/{{.id}}/{{.name}}\",\"method\":\"GET\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000},\"argsPosition\":{\"id\":\"path\",\"name\":\"path\"}}",
  "description": "RESTful 风格订单查询"
}
```

## 6. 请求处理示例

### 6.1 请求头测试
```json
{
  "name": "testRequestHeader",
  "parameters": [
    {
      "name": "headerKey1",
      "type": "string",
      "description": "请求头参数",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/request/header\",\"method\":\"GET\",\"headers\":[{\"key\":\"header_key1\",\"value\":\"{{.headerKey1}}\"}],\"timeout\":30000},\"argsPosition\":{\"headerKey1\":\"header\"}}",
  "description": "请求头测试"
}
```

### 6.2 请求参数测试
```json
{
  "name": "testRequestParameter",
  "parameters": [
    {
      "name": "parameterKey1",
      "type": "string",
      "description": "请求参数",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/request/parameter\",\"method\":\"POST\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/x-www-form-urlencoded\"}],\"timeout\":30000,\"argsToJsonBody\":true},\"argsPosition\":{\"parameterKey1\":\"body\"}}",
  "description": "请求参数测试"
}
```

### 6.3 Cookie 测试
```json
{
  "name": "testRequestCookie",
  "parameters": [
    {
      "name": "userId",
      "type": "string",
      "description": "用户ID（Cookie值）",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/request/cookie\",\"method\":\"GET\",\"headers\":[{\"key\":\"Cookie\",\"value\":\"userId={{.userId}}\"}],\"timeout\":30000},\"argsPosition\":{\"userId\":\"header\"}}",
  "description": "Cookie 测试"
}
```

## 7. 文件上传示例

### 7.1 单文件上传
```json
{
  "name": "uploadSingleFile",
  "parameters": [
    {
      "name": "file",
      "type": "object",
      "description": "文件对象",
      "required": true,
      "parameters": [
        {
          "name": "filename",
          "type": "string",
          "description": "文件名（不能为空）",
          "required": true
        },
        {
          "name": "content",
          "type": "string",
          "description": "文件内容（标准 Base64 编码）",
          "required": true
        },
        {
          "name": "contentType",
          "type": "string",
          "description": "文件媒体类型，默认 application/octet-stream",
          "required": false
        }
      ]
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/upload/webFluxSingle\",\"method\":\"POST\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"multipart/form-data\"}],\"timeout\":60000,\"argsToJsonBody\":true},\"argsPosition\":{\"file\":\"body\"}}",
  "description": "单文件上传"
}
```

工具调用参数：

```json
{
  "file": {
    "filename": "hello.txt",
    "content": "aGVsbG8=",
    "contentType": "text/plain"
  }
}
```

### 7.2 多文件上传
```json
{
  "name": "uploadMultipleFiles",
  "parameters": [
    {
      "name": "files",
      "type": "array",
      "description": "文件对象数组",
      "required": true,
      "parameters": [
        {
          "name": "file",
          "type": "object",
          "parameters": [
            {
              "name": "filename",
              "type": "string",
              "description": "文件名（不能为空）",
              "required": true
            },
            {
              "name": "content",
              "type": "string",
              "description": "文件内容（标准 Base64 编码）",
              "required": true
            },
            {
              "name": "contentType",
              "type": "string",
              "description": "文件媒体类型，默认 application/octet-stream",
              "required": false
            }
          ]
        }
      ]
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/upload/webFluxFiles\",\"method\":\"POST\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"multipart/form-data\"}],\"timeout\":60000,\"argsToJsonBody\":true},\"argsPosition\":{\"files\":\"body\"}}",
  "description": "多文件上传"
}
```

工具调用参数：

```json
{
  "files": [
    {
      "filename": "hello.txt",
      "content": "aGVsbG8=",
      "contentType": "text/plain"
    },
    {
      "filename": "empty.bin",
      "content": ""
    }
  ]
}
```

## 8. 高级功能示例

### 8.1 OAuth2 认证测试
```json
{
  "name": "testOAuth2",
  "parameters": [
    {
      "name": "token",
      "type": "string",
      "description": "OAuth2 访问令牌",
      "required": true
    }
  ],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/order/oauth2/test\",\"method\":\"GET\",\"headers\":[{\"key\":\"Authorization\",\"value\":\"Bearer {{.token}}\"}],\"timeout\":30000},\"argsPosition\":{\"token\":\"header\"}}",
  "description": "OAuth2 认证测试"
}
```

### 8.2 缓存测试
```json
{
  "name": "testCache",
  "parameters": [],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/cache\",\"method\":\"GET\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":30000},\"argsPosition\":{}}",
  "description": "缓存测试"
}
```

### 8.3 大对象响应测试
```json
{
  "name": "testBigObject",
  "parameters": [],
  "requestConfig": "{\"requestTemplate\":{\"url\":\"/test/bigObject\",\"method\":\"POST\",\"headers\":[{\"key\":\"Content-Type\",\"value\":\"application/json\"}],\"timeout\":60000},\"argsPosition\":{}}",
  "description": "大对象响应测试"
}
```

## 参数位置映射说明 (argsPosition)

### 支持的映射位置：

1. **URL 路径参数**: `"path"` - 对应 URL 模板中的 `{{.paramName}}`
2. **查询参数**: `"query"` - 对应 `queryParams` 数组中的参数
3. **请求体**: `"body"` - 配合 `argsToJsonBody: true` 使用

### 示例映射：
```json
{
  "argsPosition": {
    "id": "path",                        // 路径参数 /test/path/{{.id}}
    "userId": "query",                   // 查询参数 queryParams: [{"key": "userId", "value": "${userId}"}]
    "userName": "body"                   // JSON Body (需设置 argsToJsonBody: true)
  }
}
```

### 配置结构说明：

#### requestTemplate 配置项：
- `url`: URL 模板，路径参数支持 `{{.paramName}}` 占位符
- `method`: 只有 POST、PUT 和 PATCH 会写入请求体。GET、HEAD、DELETE 和 OPTIONS 即使配置了 `argsToJsonBody: true` 和 `argsPosition` 的 `body` 映射，也会发送空请求体。对于这些方法，请在 `argsPosition` 中使用 `path` 或 `query`，或在请求头的值中引用参数。
- `headers`: 请求头数组，每个元素包含 `key` 和 `value`。无请求体的工具会在合并模板后移除 `Content-Type`、`Content-Length` 和 `Transfer-Encoding`，由 HTTP 客户端决定空请求的传输方式。
- `queryParams`: 查询参数数组，每个元素包含 `key` 和 `value`
- `timeout`: 超时时间（毫秒）
- `argsToJsonBody`: 是否将参数转换为 JSON 请求体

#### 头部配置格式：
```json
{
  "headers": [
    {
      "key": "Content-Type",
      "value": "application/json"
    },
    {
      "key": "Authorization",
      "value": "Bearer {{.token}}"
    }
  ]
}
```

#### 查询参数配置格式：
```json
{
  "queryParams": [
    {
      "key": "userId",
      "value": "${userId}"
    },
    {
      "key": "page",
      "value": "${page}"
    }
  ]
}
```

## 使用说明

1. **参数类型**: 支持 `string`, `integer`, `number`, `boolean`, `array`, `object`
2. **必填参数**: 通过 `required` 字段控制
3. **超时设置**: 通过 `timeout` 字段设置（毫秒）
4. **请求头**: 使用 `key` 和 `value` 字段配置
5. **查询参数**: 使用 `queryParams` 数组配置，值使用 `${paramName}` 格式
6. **路径参数**: 在 URL 中使用 `{{.paramName}}` 格式
7. **参数映射**: 通过 `argsPosition` 指定参数位置：`path`、`query`、`body`、`header`

## 最佳实践

1. **从简单开始**: 先配置基本的 GET/POST 示例，逐步增加复杂度
2. **超时配置**: 
   - 简单查询: 30秒
   - 复杂操作: 45-120秒
   - 文件上传: 60秒以上
3. **错误处理**: 在业务层实现重试机制和合适的错误响应
4. **安全性**: 
   - 生产环境必须使用 HTTPS
   - 访问安全接口时包含认证头
   - 验证输入参数
5. **性能优化**: 
   - 设置合适的超时时间
   - 高频调用使用连接池
   - 监控和记录API性能

这些示例基于 **shenyu-examples-http** 项目中的真实接口，可以直接在 Shenyu 环境中使用和测试。
