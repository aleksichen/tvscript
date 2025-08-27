# Level 0: "1+1" 语法解析实施TODO清单

## 🎯 总体目标
实现能够解析 `1 + 1` 基础算术表达式的最小可行解析器

## 📋 任务分解

### Phase 1: 补充Node类型定义

- [ ] #### Task 1.1: 检查现有Node定义
**文件**: `crates/parser/src/node.rs`
**目标**: 分析现有Node枚举，确定需要添加的类型
**验收标准**: 
- [ ] 确认现有Node类型是否满足"1+1"解析需求
- [ ] 识别缺失的节点类型

- [ ] #### Task 1.2: 添加Literal节点类型
**文件**: `crates/parser/src/node.rs`
**目标**: 添加字面量节点支持
**实施内容**:
```rust
// 在Node枚举中添加:
Literal {
    value: Literal,  // 使用现有的Literal枚举
},
```
**验收标准**:
- [ ] 编译通过
- [ ] Literal节点包含Int(i64)变体
- [ ] 与现有Literal枚举集成正确

- [ ] #### Task 1.3: 修复BinaryExpr定义
**文件**: `crates/parser/src/node.rs`
**目标**: 修复BinaryExpr的op字段类型
**当前问题**: `op: AstIndex` 应该是 `op: BinaryOp`
**实施内容**:
```rust
BinaryExpr {
    op: BinaryOp,    // 修改为直接的枚举类型
    left: AstIndex,
    right: AstIndex,
},
```
**验收标准**:
- [ ] BinaryExpr.op字段为BinaryOp类型
- [ ] 编译通过，无类型错误
- [ ] 与BinaryOp枚举定义匹配

- [ ] #### Task 1.4: 添加ExpressionStatement节点
**文件**: `crates/parser/src/node.rs`
**目标**: 支持表达式作为语句
**实施内容**:
```rust
// 在Node枚举中添加:
ExpressionStatement {
    expr: AstIndex,
},
```
**验收标准**:
- [ ] ExpressionStatement节点定义正确
- [ ] 可以包装任意表达式节点
- [ ] 编译通过

### Phase 2: 实现Expr到Node转换

- [ ] #### Task 2.1: 创建转换函数框架
**文件**: `crates/parser/src/parser.rs`
**目标**: 添加Expr到Node的转换函数
**实施内容**:
```rust
impl<'source> Parser<'source> {
    /// 将Pratt解析器的Expr转换为AST的Node
    fn expr_to_node(&mut self, expr: Expr) -> Result<AstIndex> {
        // 转换逻辑
    }
}
```
**验收标准**:
- [ ] 函数签名定义正确
- [ ] 返回类型为Result<AstIndex>
- [ ] 编译通过（可以先用todo!()占位）

- [ ] #### Task 2.2: 实现整数字面量转换
**文件**: `crates/parser/src/parser.rs`
**目标**: 支持整数字面量的转换
**实施内容**:
```rust
fn expr_to_node(&mut self, expr: Expr) -> Result<AstIndex> {
    match expr {
        Expr::Integer(value) => {
            let node = Node::Literal {
                value: Literal::Int(value),
            };
            self.core.ast.push(node, Span::default())
        },
        _ => todo!("其他类型暂未实现"),
    }
}
```
**验收标准**:
- [ ] 能正确转换Expr::Integer为Node::Literal
- [ ] AST节点创建成功
- [ ] 返回正确的AstIndex

- [ ] #### Task 2.3: 实现二元运算符转换
**文件**: `crates/parser/src/parser.rs`
**目标**: 支持二元运算表达式的转换
**实施内容**:
```rust
Expr::BinaryOp { op, left, right } => {
    let left_node = self.expr_to_node(*left)?;
    let right_node = self.expr_to_node(*right)?;
    
    // 转换BinaryOp类型
    let node_op = self.convert_binary_op(op)?;
    
    let node = Node::BinaryExpr {
        op: node_op,
        left: left_node,
        right: right_node,
    };
    self.core.ast.push(node, Span::default())
},
```
**验收标准**:
- [ ] 递归转换左右子表达式
- [ ] 正确转换运算符类型
- [ ] 构建正确的BinaryExpr节点

- [ ] #### Task 2.4: 实现BinaryOp类型转换
**文件**: `crates/parser/src/parser.rs`
**目标**: 在两个BinaryOp枚举间转换
**实施内容**:
```rust
fn convert_binary_op(&self, pratt_op: crate::pratt::BinaryOp) -> Result<crate::node::BinaryOp> {
    use crate::pratt::BinaryOp as PrattOp;
    use crate::node::BinaryOp as NodeOp;
    
    match pratt_op {
        PrattOp::Add => Ok(NodeOp::Add),
        PrattOp::Subtract => Ok(NodeOp::Subtract),
        PrattOp::Multiply => Ok(NodeOp::Multiply),
        PrattOp::Divide => Ok(NodeOp::Divide),
        _ => todo!("其他运算符暂未支持"),
    }
}
```
**验收标准**:
- [ ] 支持基础算术运算符转换
- [ ] 错误处理机制正确
- [ ] 类型匹配准确

### Phase 3: 实现核心解析函数

- [ ] #### Task 3.1: 实现parse_expression()
**文件**: `crates/parser/src/parser.rs`
**目标**: 桥接Pratt解析器到AST系统
**实施内容**:
```rust
pub fn parse_expression(&mut self) -> Result<Option<AstIndex>> {
    // 检查是否还有token
    if self.core.peek(0).is_none() {
        return Ok(None);
    }
    
    // 创建临时PrattParser
    let mut pratt_parser = create_pratt_parser(&mut self.core);
    
    // 使用Pratt解析表达式
    let expr = pratt_parser.parse_expression(crate::pratt::PrecedenceLevel::Lowest);
    
    // 转换为AST节点
    let node_index = self.expr_to_node(expr)?;
    Ok(Some(node_index))
}
```
**验收标准**:
- [ ] 能成功调用Pratt解析器
- [ ] 正确转换Expr为Node
- [ ] 处理空输入情况
- [ ] 错误传播正确

- [ ] #### Task 3.2: 实现parse_statement()
**文件**: `crates/parser/src/parser.rs`
**目标**: 最小的语句解析实现
**实施内容**:
```rust
pub fn parse_statement(&mut self) -> Result<Option<AstIndex>> {
    // Level 0: 只支持表达式语句
    match self.parse_expression()? {
        Some(expr_index) => {
            let stmt_node = Node::ExpressionStatement {
                expr: expr_index,
            };
            let stmt_index = self.core.ast.push(stmt_node, Span::default())?;
            Ok(Some(stmt_index))
        },
        None => Ok(None),
    }
}
```
**验收标准**:
- [ ] 能解析表达式语句
- [ ] 正确包装为ExpressionStatement
- [ ] 返回正确的AST索引

- [ ] #### Task 3.3: 实现parse_program()
**文件**: `crates/parser/src/parser.rs`
**目标**: 程序级解析入口
**实施内容**:
```rust
pub fn parse_program(&mut self) -> Result<AstIndex> {
    let mut statements = smallvec::SmallVec::new();
    
    // Level 0: 只解析一个语句
    if let Some(stmt_index) = self.parse_statement()? {
        statements.push(stmt_index);
    }
    
    let program_node = Node::Program { statements };
    self.core.ast.push(program_node, Span::default())
}
```
**验收标准**:
- [ ] 能解析单个语句程序
- [ ] 构建正确的Program根节点
- [ ] 返回程序AST的根索引

### Phase 4: 清理和集成

- [ ] #### Task 4.1: 清理未使用的导入
**文件**: `crates/parser/src/parser.rs`
**目标**: 移除当前不需要的导入
**实施内容**:
- 移除unused imports警告中的不必要导入
- 保留Level 0实现需要的导入

**验收标准**:
- [ ] 无未使用导入警告
- [ ] 编译通过

- [ ] #### Task 4.2: 创建基础测试
**文件**: `crates/parser/src/parser.rs` (测试模块)
**目标**: 验证Level 0功能
**实施内容**:
```rust
#[cfg(test)]
mod tests {
    use super::*;
    
    #[test]
    fn test_parse_one_plus_one() {
        let mut parser = Parser::new("1 + 1");
        let program_index = parser.parse_program().unwrap();
        // 验证AST结构
    }
}
```
**验收标准**:
- [ ] `1 + 1` 解析测试通过
- [ ] `2 * 3` 解析测试通过
- [ ] `1 + 2 * 3` 优先级测试通过

### Phase 5: 验证和文档

- [ ] #### Task 5.1: 运行完整测试
**目标**: 确保所有功能正常
**验证清单**:
- [ ] `cargo check -p parser` 编译通过
- [ ] `cargo test -p parser` 测试通过
- [ ] 现有Pratt测试仍然通过
- [ ] 新的集成测试通过

- [ ] #### Task 5.2: 更新实施状态
**目标**: 记录Level 0完成状态
**内容**:
- [ ] 更新roadmap文档中的进度
- [ ] 记录实际耗时和遇到的问题
- [ ] 为Level 1做准备

## 🔄 任务执行顺序

```mermaid
graph TD
    T1[Task 1.1: 检查Node定义] --> T2[Task 1.2: 添加Literal节点]
    T2 --> T3[Task 1.3: 修复BinaryExpr]
    T3 --> T4[Task 1.4: 添加ExpressionStatement]
    T4 --> T5[Task 2.1: 创建转换框架]
    T5 --> T6[Task 2.2: 整数转换]
    T6 --> T7[Task 2.3: 二元运算转换]
    T7 --> T8[Task 2.4: BinaryOp类型转换]
    T8 --> T9[Task 3.1: parse_expression]
    T9 --> T10[Task 3.2: parse_statement]
    T10 --> T11[Task 3.3: parse_program]
    T11 --> T12[Task 4.1: 清理导入]
    T12 --> T13[Task 4.2: 创建测试]
    T13 --> T14[Task 5.1: 验证测试]
    T14 --> T15[Task 5.2: 更新状态]
```

## ⏱️ 预计时间安排

| Phase | 任务数 | 预计时间 | 累计时间 |
|-------|--------|----------|----------|
| Phase 1 | 4个任务 | 2-3小时 | 2-3小时 |
| Phase 2 | 4个任务 | 3-4小时 | 5-7小时 |
| Phase 3 | 3个任务 | 2-3小时 | 7-10小时 |
| Phase 4 | 2个任务 | 1-2小时 | 8-12小时 |
| Phase 5 | 2个任务 | 1小时 | 9-13小时 |
| **总计** | **15个任务** | **1-2天** | **最多2天** |

## 🎯 关键里程碑

### Milestone 1: Node类型完备 (Task 1.4完成后)
**验证方式**:
```bash
cargo check -p parser  # 应该编译通过
```

### Milestone 2: 转换层实现 (Task 2.4完成后)  
**验证方式**:
```rust
// 能够转换基础表达式类型
let expr = Expr::Integer(42);
let node_index = parser.expr_to_node(expr).unwrap();
```

### Milestone 3: 核心解析完成 (Task 3.3完成后)
**验证方式**:
```rust
let mut parser = Parser::new("1 + 1");
let program_index = parser.parse_program().unwrap();
// 应该返回有效的AST根索引
```

### Milestone 4: Level 0完成 (Task 5.2完成后)
**验证方式**:
```bash
cargo test -p parser  # 所有测试通过
```
**功能验证**:
- ✅ 能解析 `1 + 1` 
- ✅ 能解析 `2 * 3`
- ✅ 能解析 `1 + 2 * 3` (正确优先级)
- ✅ 输出正确的AST结构

## 🚨 注意事项

### 最小化原则
- **只实现必要功能**: 仅支持整数和基础算术运算符
- **不过度设计**: 避免添加当前不需要的抽象
- **保持简单**: 优先可工作的实现而非完美的设计

### 错误处理策略
- **基础错误传播**: 使用 `?` 操作符传播错误
- **简单错误信息**: 不做复杂的错误诊断
- **稳定性优先**: 确保不会panic，正确处理边界情况

### 兼容性要求
- **不破坏现有功能**: 现有Pratt解析器测试必须继续通过
- **向前兼容**: 为Level 1功能扩展预留接口
- **API稳定**: 公共接口在Level 0确定后不轻易变更

## 📝 任务执行记录

_在执行每个任务时，请在此处记录：_
- _任务完成时间_
- _遇到的问题和解决方案_  
- _实际代码改动情况_
- _测试结果_

### Task执行状态
- [ ] **Task 1.1** - 检查现有Node定义
- [ ] **Task 1.2** - 添加Literal节点类型
- [ ] **Task 1.3** - 修复BinaryExpr定义
- [ ] **Task 1.4** - 添加ExpressionStatement节点
- [ ] **Task 2.1** - 创建转换函数框架
- [ ] **Task 2.2** - 实现整数字面量转换
- [ ] **Task 2.3** - 实现二元运算符转换
- [ ] **Task 2.4** - 实现BinaryOp类型转换
- [ ] **Task 3.1** - 实现parse_expression()
- [ ] **Task 3.2** - 实现parse_statement()
- [ ] **Task 3.3** - 实现parse_program()
- [ ] **Task 4.1** - 清理未使用的导入
- [ ] **Task 4.2** - 创建基础测试
- [ ] **Task 5.1** - 运行完整测试
- [ ] **Task 5.2** - 更新实施状态

---

## 🎉 Level 0 成功标准

### 功能要求
1. ✅ **基础解析**: 成功解析 `1 + 1` 表达式
2. ✅ **正确优先级**: 正确解析 `1 + 2 * 3` 
3. ✅ **AST输出**: 生成正确的AST结构
4. ✅ **错误处理**: 基础的错误处理和报告

### 质量要求  
1. ✅ **编译通过**: 无编译错误
2. ✅ **测试通过**: 所有测试用例通过
3. ✅ **性能可接受**: 基础性能要求满足
4. ✅ **代码清晰**: 代码结构清晰，易于理解

### 文档要求
1. ✅ **API文档**: 核心函数有基础文档注释
2. ✅ **测试用例**: 覆盖主要功能的测试
3. ✅ **实施记录**: 完整的任务执行记录

**Level 0完成后，将具备解析基础算术表达式的能力，为Level 1的功能扩展奠定坚实基础。**