# 1. 更新说明

## 1.1. (0.1.2)

- 支持对目录进行处理

支持对目录中的 class、jar/war 文件进行处理

支持在启动参数中指定一个或多个 jar/war 包或目录

在处理时，会将指定的 jar/war 包及指定目录合并为一个新的 jar 包后再处理：

a. 对于指定的 jar/war 包及指定目录中的后缀为 .jar/.war 的文件，将其中的 class 文件进行合并

b. 对于指定目录中的后缀非 .jar/.war 的文件进行合并

合并 jar/war 包中的 class 文件时，支持仅将指定包名的 class 文件合并到新的 jar 包中

合并产生的新 jar 包信息如下：

保存在指定的第一个 jar/war 包所在目录中（若第一个是目录则在该目录中）

文件名为第一个 jar/war 包加上“-javacg2_merged.jar”

第一层目录为每个被合并的 .jar/.war 文件或目录的名称

- 支持插件功能

提供用于生成 Java 方法 UML 时序图的插件功能

- 输出文件路径指定方式变化

不再通过 JVM 选项“-Doutput.file=”指定输出文件路径，默认将输出文件生成在指定的第一个 jar 包所在目录中（若第一个是目录则在该目录中）

方法调用关系文件名为第一个 jar 包或合并后的 jar 包加上“.txt”

注解信息文件名为第一个 jar 包或合并后的 jar 包加上“-annotation.txt”

## 1.2. (0.1.3)

生成的注解信息文件中增加类上的注解信息，包含注解名称、注解属性名称及属性值；增加方法上的注解的注解属性名称及属性值

## 1.3. (0.1.5)

在对类进行处理时，跳过重复同名类

## 1.4. (0.1.7)

支持人工添加缺失的方法调用关系（定制化代码开发）

具体说明可参考 [https://github.com/Adrninistrator/java-all-call-graph/blob/main/extensions.md](https://github.com/Adrninistrator/java-all-call-graph/blob/main/extensions.md) 中的相关内容

## 1.5. (0.1.8)

生成方法代码行号信息文件，文件名以“-line_number.txt”结尾

## 1.6. (0.1.9)

对于某个类调用自身类的类调用关系，也会生成在输出文件中

## 1.7. (0.2.0)

在处理注解的属性值时，支持使用自定义类处理，自定义类需要实现`com.adrninistrator.javacg.extensions.annotation_attributes.AnnotationAttributesFormatorInterface`接口

可使用 java-all-call-graph 中的`com.adrninistrator.jacg.extensions.annotation_attributes.AllAnnotationAttributesFormator`类

## 1.8. (0.2.1)

对于接口之间的继承关系，在内存中进行记录

## 1.9. (0.2.2)

方法调用对象中增加字段

## 1.10. (1.0.0)

- 指定需要合并的包名时增加支持目录

通过`merge.class.in.jar.package`参数指定需要合并的包名时，增加对“BOOT-INF/classes/”目录中的 class 文件进行处理，对应 Spring Boot Maven Plugin 插件生成的 jar 包
参数换了

- 支持 TimeTask 构造函数调用 run 方法

- 增加配置文件及参数

```
config.properties
jar_dir.properties
packages.properties
```

- 支持通过代码指定配置参数

- 支持获取方法调用中使用的参数值、被调用对象类型等

## 1.11. (1.0.16)

在输出的`method_call`文件中，增加增加调用方法返回类型，使被调用方法返回类型更准确

## 1.12. (2.0.7)

支持分析同名的 jar 包、目录

为了使代码及配置文件与“jacg”更容易区分，对代码及配置文件进行以下名称修改

|内容|修改前的名称|修改后的名称|
|---|---|---|
|包名|com.adrninistrator.javacg|com.adrninistrator.javacg2|
|主类|com.adrninistrator.javacg.stat.JCallGraph|com.adrninistrator.javacg2.entry.JavaCG2Entry|
|目录、文件名称|javacg|javacg2|
|类名前缀|JavaCG|JavaCG2|

`当升级到该版本时，假如之前有对目录进行过分析，则相关目录中的“-javacg_merged.jar”文件需要删除`

## 1.13. (2.0.8)

### 1.13.1. 增加配置文件

_javacg2_config/ignore_class_name.properties

在处理 class 文件时，假如 class 文件对应类名在当前文件中，则不处理对应的类

### 1.13.2. 增加生成的文件

```
类的继承或实现的泛型信息	class_ext_impl_generics_type
类的签名中的泛型信息	class_signature_generics_type
java-callgraph2 组件使用的配置参数   javacg2_config
```

### 1.13.3. 删除生成的文件

```
类的签名中继承或实现的泛型关系	class_sig_ext_impl_generics
类的签名中涉及继承与实现的信息 1	class_signature_ei1
类的签名中的泛型信息	class_signature_generics
```

### 1.13.4. 生成的文件增加字段

主要涉及内容：是否数组、泛型相关的数据、Spring Controller 方法是否可能用于文件/上传下载

```
非静态字段集合中涉及的泛型类型	field_generics_type
字段信息	field_info
dto 的 get 方法及字段	get_method
方法参数集合中涉及的泛型类型	method_arg_generics_type
方法参数	method_argument
方法的信息	method_info
方法返回集合中涉及的泛型类型	method_return_generics_type
dto 的 set 方法及字段	set_method
static、final 字段初始化方法信息	sf_field_method_call
Spring Controller 信息	spring_controller
```

## 1.14. (2.1.0)

### 1.14.1. 增加输出文件

```
dup_class_info  重复类的信息
dup_method_info 重复类的方法的信息
enum_init_arg_field 枚举类构造函数参数与字段赋值关系
enum_init_assign_info   枚举类初始化赋值信息
method_return_const_value    方法返回的常量值（含 null）
method_return_field_info    方法返回的字段（含枚举）
```

### 1.14.2. 修改输出文件

|文件名|操作|内容|
|---|---|---|
|class_info|增加列|类在 jar 包中的路径|
|method_call|增加列|被调用方，对象数组的维度，为 0 代表不是数组类型|
|method_call|增加列|描述信息，默认为空|

## 1.15. (3.0.3)

### 1.15.1. 修改配置相关枚举类包名

|修改前的类名|修改后的类名|
|---|---|
|com.adrninistrator.javacg2.common.enums.JavaCG2ConfigKeyEnum|com.adrninistrator.javacg2.conf.enums.JavaCG2ConfigKeyEnum|
|com.adrninistrator.javacg2.common.enums.JavaCG2OtherConfigFileUseListEnum|com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum|
|com.adrninistrator.javacg2.common.enums.JavaCG2OtherConfigFileUseSetEnum|com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseSetEnum|

### 1.15.2. 修改配置相关方法名称

|修改前的方法|修改后的方法|
|---|---|
|com.adrninistrator.javacg2.conf.BaseConfigureWrapper:setConfig|com.adrninistrator.javacg2.conf.BaseConfigureWrapper:setMainConfig|

### 1.15.3. 删除配置文件

通过以下新增的配置文件能够达到相同的控制效果

```
_javacg2_config/ignore_class_name.properties
_javacg2_config/ignore_jar_file_keyword.properties
_javacg2_config/ignore_jar_file_name.properties
_javacg2_config/jar_dir_merge_file_type.properties
_javacg2_config/packages.properties
```

### 1.15.4. 增加配置文件

#### 1.15.4.1. _javacg2_merge_file_switch 目录

用于控制在合并 jar 文件时需要忽略特定内容的开关，包括目录中的 class、jar、war 文件，jar/war 文件中的 class、jar 文件，目录、jar/war 文件中的其他类型文件等

`在 _javacg2_config/jar_dir.properties 中指定的配置包含多个 jar/war/class 文件时，仅当某个 jar/war/class 文件会被合并到最终用于解析析的 jar 文件时，才会被解析`

每个文件用于控制以上一种场景，使用表达式语言方式配置：

```
ignore_class_in_dir.av
ignore_class_in_jar_war.av
ignore_jar_in_dir.av
ignore_jar_in_jar_war.av
ignore_other_in_dir.av
ignore_other_in_jar_war.av
ignore_war_in_dir.av
```

#### 1.15.4.2. _javacg2_parse_class_method_switch 目录

控制解析类及方法时是否需要忽略的开关

每个文件用于控制以上一种场景，使用表达式语言方式配置：

```
parse_ignore_class.av
parse_ignore_method.av
```

#### 1.15.4.3. _javacg2_parse_method_call_switch 目录

控制解析方法调用时是否需要忽略的开关，包括仅通过被调用方法判断、仅通过调用方法判断、通过调用方法与被调用方法判断

每个文件用于控制以上一种场景，使用表达式语言方式配置：

```
parse_ignore_method_call_ee.av
parse_ignore_method_call_er.av
parse_ignore_method_call_er_ee.av
```

### 1.15.5. 支持解析 .jar 文件中的 .jar 文件

支持解析 .jar 文件中的 .jar 文件，例如 spring-boot 等打包方式生成的 .jar 文件中 BOOT-INF/lib 目录中的 .jar 文件

## 1.16. (3.0.4)

修改对于方法调用中被调用对象或参数使用静态字段方法调用返回值时记录的数据格式

通过实现与继承关系添加的方法调用支持通过表达式配置为忽略

支持记录通过表达式忽略的数据信息到文件

用于忽略方法调用的表达式中增加方法调用类型字段

修改表达式语言使用方式示例文档

增加用于在 Aviator 表达式语言组件使用的忽略大小写字符串判断方法

## 1.17. (3.0.6)

### 1.17.1. _javacg2_config/config.properties 配置文件增加参数

```
# 表达式执行时是否开启调试模式，若开启会在应用日志中输出表达式执行时的详细信息
el.debug.mode=false
```

### 1.17.2. 表达式支持输出调试信息

见上述开关

### 1.17.3. 表达式增加允许配置的参数

```
## （允许使用的变量）{变量名称} {变量类型} {变量描述} {变量示例}
## {file_dir_path} {String} {目录中的文件所在目录绝对路径，以斜杠/为分隔符，不以分隔符结尾} {D:/a, /tmp/a}
## {file_dir_path} {String} {jar/war 文件中的文件所在目录相对路径，相对根目录的路径，以斜杠/为分隔符，不以分隔符开头或结尾} {a/b, a/b}
```

## 1.18. (3.0.7)

### 1.18.1. 增加配置参数

— _javacg2_config/config.properties

```
# 解析方法调用时，通过 new 创建的被调用类型使用原始类型还是实际类型
# 例如 Super1 obj = new Child1(); obj.func1(); ，则被调用对象的原始类型为 Super1，实际类型为 Child1
# only_raw 仅记录原始类型	only_actual 仅记录实际类型	raw_actual 记录原始类型+实际类型
handle.callee.new.raw.actual=only_actual

# 解析方法调用时，被调用对象为 Spring Bean，类型使用原始类型还是实际类型（支持字段注入、getBean() 方法）
# 例如 Spring Bean 字段定义的类型为 Super1，实际注入的类型为 Child1，则被调用对象的原始类型为 Super1，实际类型为 Child1
# only_raw 仅记录原始类型	only_actual 仅记录实际类型	raw_actual 记录原始类型+实际类型
handle.callee.spring.bean.raw.actual=only_actual
```

### 1.18.2. 增加配置文件

- _javacg2_merge_file_switch/ignore_jar_war_by_class_dir_prefix.av

```
## （作用）在 合并需要解析的目录或 jar/war 文件时 使用的表达式
## （作用）若当前配置文件中的表达式执行结果为 true，则跳过合并（及解析）对应的文件
## （作用）若表达式执行结果为 false，或未指定表达式，则当前配置不会跳过对应的文件
## （范围）通过 class 文件目录的不同层级的路径前缀判断是否跳过合并当前 jar/war 文件
## （范围）相当于通过 jar/war 文件中类的包名控制是否跳过合并当前 jar/war 文件
## （范围）以下参数为 jar/war 文件中的 class 文件目录的不同层级的路径前缀集合
## （范围）集合中的元素类型为字符串，以/作为分隔符，不会以分隔符开头或结尾
## （范围）例如 jar 文件中有 a1/c1.class、a2/b2/c2.class，则该 jar 文件中的 class 文件目录 1 级路径前缀有 a1、a2，2 级路径前缀有 a2/b2，没有大于 2 级的路径前缀
## （范围）在使用以下 class_dir_prefix_level_ 参数时，需要以 class_dir_prefix_level_ 开头，后续通过数字指定 class 文件路径层级
## （范围）例如 class_dir_prefix_level_3 代表第 3 级 class 文件路径集合
## （范围）以下的 file_name file_dir_path 均代表需要判断是否需要跳过合并的 jar/war 文件
## （表达式使用示例文件）请参考 el_example.md
## （允许使用的变量）{变量名称} {变量类型} {变量描述} {变量值示例}
## {class_dir_prefix_level_} {Set} {jar/war 文件中的 class 文件目录的不同层级的路径前缀集合} {集合：('a'), 集合：('a', 'a/b')}
## {file_name} {String} {文件名称} {a.class, a.xml}
## {file_dir_path} {String} {目录中的文件所在目录绝对路径，以斜杠/为分隔符，不以分隔符结尾} {D:/a, /tmp/a}
```

### 1.18.3. 优化 method_info 文件中的方法指令 hash

对应 java-all-call-graph 项目 method_info 数据库表的 method_instructions_hash 字段

某个类中其他方法被修改时，可能导致未被修改的方法指令 hash 发生变化，优化这个问题

## 1.19. (3.0.8)

优化 Exception table 中的 end 指令处理时可能超过限制的问题

## 1.20. (3.0.9)

合并 jar 文件，jar/war 中的 jar 文件被忽略时，避免被写到 jar_info 输出文件中

## 1.21. (3.0.10)

解决生成的 jar_info 文件可能漏掉 jar 文件的问题

## 1.22. (3.1.0)

### 1.22.1. 生成文件格式修改

- dto 的 get 方法及字段

增加字段：方法返回类型，包含数组标志

- 方法的注解

增加字段：方法返回类型，包含数组标志

- 方法参数的注解

增加字段：方法返回类型，包含数组标志

- 方法参数集合中涉及的泛型类型

增加字段：方法返回类型，包含数组标志

- 方法参数

增加字段：方法返回类型，包含数组标志

- 方法调用的信息

增加字段：方法返回类型，包含数组标志

- 方法调用使用方法调用返回值

增加字段：被调用方，方法返回类型，包含数组标志

- 方法调用使用静态字段信息

增加字段：调用方，方法返回类型，包含数组标志

- 方法的 catch 信息

增加字段：方法返回类型，包含数组标志

- 方法的 finally 信息

增加字段：方法返回类型，包含数组标志

- 方法代码行号

增加字段：方法返回类型，包含数组标志

- 方法返回值对应的方法序号

增加字段：方法返回类型，包含数组标志

- 方法返回值对应的方法调用 ID

增加字段：方法返回类型，包含数组标志

- 方法返回的常量值（含 null）

增加字段：方法返回类型，包含数组标志

- 方法返回的字段（含枚举）

增加字段：方法返回类型，包含数组标志

- 方法返回集合中涉及的泛型类型

增加字段：方法返回类型，包含数组标志

- 方法通过 throw 抛出的异常信息

增加字段：方法返回类型，包含数组标志

- MyBatis XML 中格式化后的 sql 文本（使用 MySQL）

增加对应的输出文件

- dto 的 set 方法及字段

增加字段：方法返回类型，包含数组标志

- Spring Controller 信息

增加字段：方法返回类型，包含数组标志

- Spring 定时任务信息，通过注解定义

增加字段：方法返回类型，包含数组标志

### 1.22.2. 计算方法 HASH 增加返回类型

之前计算方法 HASH 作为方法唯一标识时，使用完整类名+方法名+方法参数类型；从当前版本开始，在以上基础上增加方法返回类型

即使用完整类名+方法名+方法参数类型+方法返回类型计算方法 HASH

### 1.22.3. 优化 method_info 文件中的方法指令 hash

某个类中其他方法被修改时，可能导致未被修改的 lambda 表达式方法指令 hash 发生变化，优化这个问题

## 1.23. (3.2.0)

### 1.23.1. 在代码中指定配置参数时支持使用默认值

在代码中指定配置参数时，若存在参数值未指定，则使用默认值，简化代码

### 1.23.2. 增加输出文件

method_call_non_static_field    方法调用使用非静态字段信息

method_call_static_field_mcr    方法调用使用静态字段方法调用返回值

### 1.23.3. 输出文件类型修改

method_call_info    方法调用的信息

type 修改

删除    nof 字段的名称

增加    nsf 非静态字段

### 1.23.4. 优化配置参数提示方式

当配置参数使用有误时，同时提示在配置文件及代码中进行配置的方式

## 1.24. (3.3.0)

### 1.24.1. 修改对 jar 文件中的其他文件解析类的接口方法返回值

com.adrninistrator.javacg2.extensions.codeparser.JarEntryOtherFileParser:parseJarEntryOtherFile 方法返回类型由 void 修改为 boolean

### 1.24.2. 解析 jar 文件中其他文件并将结果保存在文件的类支持生成多个文件

修改 com.adrninistrator.javacg2.extensions.codeparser.AbstractSaveData2FileParser 类，支持解析 jar 文件中其他文件并将结果保存在文件的一个类中生成多个文件

### 1.24.3. 生成 jar_info 文件时增加记录最终解析的 jar 文件路径

类型为 FJ

### 1.24.4. 修改生成的文件内容

- spring_bean

增加以下列

```
在 Java 代码中定义时，使用的注解类名
在 XML 中定义时对应的文件路径，或在 Java 代码中定义时所在的类名
```

- spring_task

增加以下列

```
在 XML 中定义时对应的文件路径，或在 Java 代码中定义时所在的类名
```

### 1.24.5. 增加生成的文件

- spring_scan_package_java

Java 代码中定义的 Spring 的包扫描路径

- spring_aop_aspect_java

Java 代码中定义的 Spring AOP Aspect

- spring_aop_pointcut_java

Java 代码中定义的 Spring AOP Pointcut

- spring_aop_advice_java

Java 代码中定义的 Spring AOP Advice

### 1.24.6. 增加配置参数

在配置文件_javacg2_config/config.properties 增加以下参数

- merge.separate.fat.jar

在合并需要解析的 jar 文件时，是否合并出一个单独的 fat jar。仅包含 .class 文件，且所有的 jar 文件都合并到从根目录开始

## 1.25. (4.0.0)

### 1.25.1. INVOKEDYNAMIC 指令被调用方法信息修正

#### 1.25.1.1. 增加方法调用类型 `_BSM`

对应 INVOKEDYNAMIC 指令调用的 BootstrapMethod

#### 1.25.1.2. INVOKEDYNAMIC 指令调用 Lambda 表达式被调用方法参数类型

之前版本中对于 INVOKEDYNAMIC 指令调用 Lambda 表达式的被调用方法，获取的方法参数类型不正确，从当前版本开始会进行修正

#### 1.25.1.3. INVOKEDYNAMIC 指令调用非 Lambda 表达式的调用关系不输出

若 INVOKEDYNAMIC 指令调用的方法不是 Lambda 表达式，则对应的 DYN 类型的方法调用关系不输出到文件，仅输出新增的`_BSM`类型的方法调用

### 1.25.2. _javacg2_config/config.properties 配置参数修改

- output.root.path 配置参数作用修改

当前参数增加以下作用

在解析 jar 文件时，若需要合并 jar、war 文件、目录合并为新的 jar 文件，所在目录由该参数控制，默认生成到需要解析的第一个文件、目录所在目录

### 1.25.3. _javacg2_config/config.properties 配置参数增加

- 增加配置参数 parse.component.compatibility.mode

是否使用 Java 组件兼容性检查模式，仅解析类、方法、字段等基础信息

- 增加配置参数 parse.only.class.mode

是否仅解析类信息，比 parse.component.compatibility.mode 优先级高

### 1.25.4. 修改输出文件

- class_reference

增加字段 jar_num，类所在的 jar 文件序号

- field_info

增加字段 jar_num，字段所在的 jar 文件序号

- spring_bean

增加字段 profile，Spring Bean 的 profile

### 1.25.5. 增加输出文件

- dup_class_reference

重复同名类引用的类

- dup_field_info

重复同名类的字段信息

- field_usage_other

使用其他类中字段的使用情况

- jacg_config

java-all-call-graph 组件使用的配置参数

- method_call_raw_callee

方法调用被调用对象的原始类型

- package_info

包名信息

### 1.25.6. 支持 JDK9 及以上版本-处理 .jmod 文件

- 增加配置参数

_javacg2_config/config.properties 配置文件增加以下参数

jmod.program.path

指定用于解析 .jmod 文件的 jmod 程序完整路径

假如指定的 .jmod 文件在 JDK 的 jmods 目录中，可找到 bin 目录的 jmod 程序，则当前参数可省略

假如无法找到 JDK bin 目录的 jmod 程序，则当前参数不能省略

- .jmod 文件处理

于 .jmod 文件，仅合并其中 classes/ 目录下的 .class 文件

### 1.25.7. 支持 JDK9 及以上版本-处理 Multi-release jar 文件

对于 META-INF/MANIFEST.MF 文件中有指定“Multi-Release: true”的 jar 文件，支持处理 META-INF/versions/{N} 目录中的 class 文件，按照类加载器的顺序选择对应的类并解析

- 增加配置参数

_javacg2_config/config.properties 配置文件增加以下参数

jdk.runtime.major.version

解析的 jar 文件在运行时使用的 JDK 主版本号

例如 8、11、17、21 等
					
默认为 8 ，代表 JDK8 及以下版本

### 1.25.8. 生成的配置参数使用情况文件增加表达式参数

在生成的配置参数使用情况文件_javacg2_all_config.md、_javacg2_used_config.md 中，增加输出表达式参数

### 1.25.9. 表达式配置参数修改

#### 1.25.9.1. 允许使用表达式的变量枚举修改

增加公共的允许使用表达式的变量枚举 com.adrninistrator.javacg2.el.enums.CommonElAllowedVariableEnum

原有的 com.adrninistrator.javacg2.el.enums.JavaCG2ElConfigEnum 枚举中的以下常量移动到以上新增的枚举中

```
EAVE_METHOD_CALL_TYPE
EAVE_MC_ER_CLASS_NAME
EAVE_MC_ER_PACKAGE_NAME
EAVE_MC_ER_SIMPLE_CLASS_NAME
EAVE_MC_ER_METHOD_NAME
EAVE_MC_ER_METHOD_ARG_NUM
EAVE_MC_ER_FULL_METHOD
EAVE_MC_EE_CLASS_NAME
EAVE_MC_EE_PACKAGE_NAME
EAVE_MC_EE_SIMPLE_CLASS_NAME
EAVE_MC_EE_METHOD_NAME
EAVE_MC_EE_METHOD_ARG_NUM
EAVE_MC_EE_FULL_METHOD
```

#### 1.25.9.2. 方法调用相关的表达式配置修改

删除以下方法调用相关的表达式配置文件及 JavaCG2ElConfigEnum 枚举中的对应常量

```
_javacg2_parse_method_call_switch/parse_ignore_method_call_ee.av
_javacg2_parse_method_call_switch/parse_ignore_method_call_er.av
```

原有的方法调用相关的表达式配置文件由_javacg2_parse_method_call_switch/parse_ignore_method_call_er_ee.av 改名为_javacg2_parse_method_call_switch/parse_ignore_method_call.av，对应的枚举常量从 JavaCG2ElConfigEnum.ECE_PARSE_IGNORE_METHOD_CALL_ER_EE 修改为 JavaCG2ElConfigEnum.ECE_PARSE_IGNORE_METHOD_CALL

即方法调用相关的表达式不再单独保留通过调用方法或被调用方法指定是否需要解析方法调用的配置文件，都合并到一个配置文件中

### 1.25.10. 表达式配置增加

- _javacg2_parse_method_call_switch/parse_ignore_method_call_type_value_caller.av

指定处理方法调用时解析被调用对象和参数可能的类型与值需要跳过哪些方法，通过调用方法判断

### 1.25.11. XML 中的 Spring Bean 支持通过表达式过滤，包括 profile

增加表达式配置文件 _javacg2_handle_xml_switch/handle_ignore_spring_bean_in_xml.av ，支持通过 Spring Bean 名称、类名、profile 指定 XML 中定义的哪些 Spring Bean 需要写入文件

示例见 java-all-call-graph 项目的 test.runbycodemain.TestRBCRunnerWriteCallGraphFile 类

## 1.26. (4.0.1)

### 1.26.1. 问题修复

- 记录有使用的 EL 表达式配置修复

在之前的版本中，记录有使用的 EL 表达式配置修复有误，在当前版本修复

- 记录 EL 表达式忽略数据日志线程可能无法结束

在之前的版本中，记录 EL 表达式忽略数据日志的线程可能无法在操作完毕后自动结束，在当前版本修复

### 1.26.2. 修改内部方法

```
表达式处理相关
打印配置参数相关
```

## 1.27. (4.0.2)

### 1.27.1. 示例修改

不影响功能

## 1.28. (4.0.3)

### 1.28.1. 解决解析 throw 的对象未识别到 catch 的异常对象问题

```java
public class TestException1 {

    public static void test1(int a) {
        try {
            int b = 1 / (a - 1);
        } catch (ArithmeticException e) {
            throw e;
        }
    }
}
```

在之前的版本中输出的 method_throw 文件中没有包含 throw 的对象属于 catch 的异常对象的情况，解决该问题

## 1.29. (4.0.4)

### 1.29.1. method_annotation 文件增加字段

在生成 method_annotation 文件时，增加对应的 jar 文件序号字段

### 1.29.2. 支持解析方法调用中数组类型的信息

#### 1.29.2.1. 常见方法

在 Java 代码中，变长参数以数组形式实现，常见的方法如下：

```java
// JDK 常用方法
String.format(String format, Object... args)
System.out.printf(String format, Object... args)
Arrays.asList(T... a)

// 日志相关
Logger.info(String msg, Object... params)

// 反射相关
Class.getDeclaredMethod(String name, Class<?>... parameterTypes)
Constructor.newInstance(Object... initargs)
Method.invoke(Object obj, Object... args)

// Spring 相关
JdbcTemplate.update(String sql, Object... args)
```

#### 1.29.2.2. 支持解析的内容

对于方法调用中被调用对象或方法参数使用数组形式的场景，支持解析对应数组元素的类型或常量值等信息

假如数组元素可能有不同的组合，也支持分别解析，通过以下“数组值组合序号”区分不同的组合

#### 1.29.2.3. 解析结果格式

解析结果生成在 method_call_info 文件中，文件包含以下列：

```
方法调用序号，从 1 开始
被调用对象或参数序号，0 代表被调用对象，1 开始为参数
序号，从 0 开始，大于 0 代表有多种可能
类型，含义参考 JavaCG2MethodCallInfoTypeEnum 类
是否为数组格式，1: 是，0: 否
数组值组合序号，从 0 开始，非数组时为-1
数组维度，从 1 开始，非数组时为 0
数组下标，逗号分隔，如"0"、"0,1"、"0,1,2"
值的类型，含义参考 JavaCG2ConstantTypeEnum 类
对应的值
调用方，完整方法（类名+方法名+参数）
方法返回类型，包含数组标志
```

#### 1.29.2.4. 代码与结果示例-1

- 代码示例

```java
    private void useArray(Object obj) {
    }

    private void testUse3() {
        useArray(new int[]{3241, 3241});
        useArray(new int[]{2896, 746});
    }
```

- 结果示例

以上 testUse3 方法中两次调用 useArray 方法的方法调用序号分别为 142、143

|方法调用序号|被调用对象或参数序号|序号|类型|是否为数组格式|数组值组合序号|数组维度|数组下标|值的类型|对应的值|调用方完整方法（类名+方法名+参数）|方法返回类型|
|---|---|---|---|---|---|---|---|---|---|---|---|
|142|0|0|nov|0|-1|0|||this|test.callgraph.array.TestUseArray1:testUse3()|void|
|142|1|0|t|1|0|1|0||int|test.callgraph.array.TestUseArray1:testUse3()|void|
|142|1|0|v|1|0|1|0|int|3241|test.callgraph.array.TestUseArray1:testUse3()|void|
|142|1|1|t|1|0|1|1||int|test.callgraph.array.TestUseArray1:testUse3()|void|
|142|1|1|v|1|0|1|1|int|3241|test.callgraph.array.TestUseArray1:testUse3()|void|
|143|0|0|nov|0|-1|0|||this|test.callgraph.array.TestUseArray1:testUse3()|void|
|143|1|0|t|1|0|1|0||int|test.callgraph.array.TestUseArray1:testUse3()|void|
|143|1|0|v|1|0|1|0|int|2896|test.callgraph.array.TestUseArray1:testUse3()|void|
|143|1|1|t|1|0|1|1||int|test.callgraph.array.TestUseArray1:testUse3()|void|
|143|1|1|v|1|0|1|1|int|746|test.callgraph.array.TestUseArray1:testUse3()|void|

#### 1.29.2.5. 代码与结果示例-2

- 代码示例

```java
    private void useArray(Object obj) {
    }

    private void testUse5() {
        int a = 100;
        int b = 200;
        long v = System.currentTimeMillis();
        if (v % 7 == 0) {
            a = 111;
            b = 112;
        } else {
            if (v % 3 == 0) {
                a = 221;
            }
            if (v % 2 == 0) {
                b = 332;
            }
        }
        useArray(new int[]{a, b});
    }
```

- 结果示例

|方法调用序号|被调用对象或参数序号|序号|类型|是否为数组格式|数组值组合序号|数组维度|数组下标|值的类型|对应的值|调用方完整方法（类名+方法名+参数）|方法返回类型|
|---|---|---|---|---|---|---|---|---|---|---|---|
|148|0|0|nov|0|-1|0|||this|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|0|t|1|0|1|0||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|0|v|1|0|1|0|int|111|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|0|nov|1|0|1|0||a|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|1|t|1|0|1|1||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|1|v|1|0|1|1|int|112|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|1|nov|1|0|1|1||b|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|2|t|1|1|1|0||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|2|v|1|1|1|0|int|221|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|2|nov|1|1|1|0||a|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|3|t|1|1|1|1||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|3|v|1|1|1|1|int|332|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|3|nov|1|1|1|1||b|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|4|t|1|2|1|0||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|4|v|1|2|1|0|int|221|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|4|nov|1|2|1|0||a|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|5|t|1|2|1|1||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|5|v|1|2|1|1|int|200|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|5|nov|1|2|1|1||b|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|6|t|1|3|1|0||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|6|v|1|3|1|0|int|100|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|6|nov|1|3|1|0||a|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|7|t|1|3|1|1||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|7|v|1|3|1|1|int|332|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|7|nov|1|3|1|1||b|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|8|t|1|4|1|0||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|8|v|1|4|1|0|int|100|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|8|nov|1|4|1|0||a|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|9|t|1|4|1|1||int|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|9|v|1|4|1|1|int|200|test.callgraph.array.TestUseArray1:testUse5()|void|
|148|1|9|nov|1|4|1|1||b|test.callgraph.array.TestUseArray1:testUse5()|void|

## 1.30. (4.0.5)

使用配置文件指定配置参数时，支持通过代码指定配置文件根目录路径

## 1.31. (4.0.6)

### 1.31.1. 增加配置参数限制 EL 表达式忽略数据文件的最大行数

在配置文件 _javacg2_config/config.properties 中增加配置参数 el.ignore.data.max.line.num，默认 10 万行

## 1.32. (4.0.7)

### 1.32.1. 表达式配置参数增加默认值

当前项目中，_javacg2_parse_class_method_switch/parse_ignore_method.av 配置文件默认会跳过解析 hashCode、equals 方法

其他表达式配置参数默认值都是空

### 1.32.2. 配置参数赋值优化

当配置参数赋值为非法值时，优化错误提示

## 1.33. (4.0.8)

执行各类操作时生成的配置文件格式优化

## 1.34. (4.1.0)

### 1.34.1. 增加输出文件

- method_call_field_actual_type

方法调用被调用对象为非静态字段时的实际类型（运行时多态）

- spring_di_field

Spring 依赖注入字段信息

## 1.35. (4.2.0)

### 1.35.1. class_reference 输出文件增加引用位置列

Jar兼容性检查A2引用位置分类：class_reference / dup_class_reference 输出文件增加第4列“引用位置”，记录被引用类在引用类中的引用位置（同一个被引用类可能在多个位置出现，多个位置以,分隔）

新增枚举 com.adrninistrator.javacg2.common.enums.ClassReferencePositionEnum：

|引用位置|含义|JVM行为|
|---|---|---|
|supertype|超类/接口|类加载（链接）期即 NoClassDefFoundError，必现，修复排序第一|
|field_type|字段类型|反射访问字段元数据时失败，条件失败|
|method_signature|方法签名（参数/返回类型/throws）|反射查询方法元数据/调用时失败，条件失败|
|annotation|注解（类/方法/字段上的注解引用）|注解被 JVM 静默丢弃，不抛异常，但可能行为静默变化（框架反射读取失效，如 @PostConstruct 不执行）|
|method_body|方法体（及其他引用位置）|执行到对应代码行才失败，条件失败，生产风险主要来源|

实现：ClassHandler.recordReferencedClass() 按引用位置分桶收集（超类/接口、字段类型、方法签名、注解集合为现有逻辑，方法体为常量池引用减去以上位置），排序后输出

### 1.35.2. 支持使用多线程并行解析

在配置文件 _javacg2_config/config.properties 中增加配置参数 parse.thread.num，用于指定解析使用的并行线程数量，默认值 0，代表自动设置（取 min(4, 机器逻辑 CPU 数量)）；1 代表使用串行解析，处理行为与历史版本一致；大于 1 时使用指定的线程数量

大于 1 时使用多线程并行解析，效果如下：

- 生成文件的内容与串行解析完全一致（逐字节相同），下游处理不需要任何调整
- 实测（bcprov 完整模式，4 线程）解析耗时约为串行解析的 1/2
- 参数建议值为 0（自动）或 4（12 逻辑 CPU 环境实测 4 线程效果优于 8 线程，可结合机器 CPU 核心数与解析输入大小调整，不建议大于机器逻辑 CPU 数量）

注意事项：

- 解析输入较小（数千个类以下）时可设置为 1，避免并行固定开销
- JVM 堆内存较小时并行解析的加速效果会降低
- 已注册方法调用处理扩展类时，会自动回退串行解析
- 方法注解解析、注解属性格式化、Spring XML 解析扩展类的相关方法会被多线程并发调用，实现需要保证线程安全

### 1.35.3. 解析速度优化

实测解析速度提升如下（输出内容与优化前一致）：

- 完整模式串行解析耗时约为原来的 1/2，并行解析（4 线程）耗时约为原来串行解析的 1/3
- 兼容模式串行解析耗时约为原来的 1/2（实测 bcprov 10.5 秒降为 4.4 秒）
- 仅解析类信息模式总耗时降低约 40%（实测输入 159MB、8.1 万个类，50.2 秒降为 30.2 秒）
- 合并 jar 文件耗时降低约 40%（实测输入 159MB，29.6 秒降为 17.6 秒）
- 对 jar 文件的遍历次数从 3 遍减少为 2 遍

其他影响：

- 合并 jar 文件改为不压缩存储，对应的合并 jar 文件磁盘占用会增大约 2.3 倍
- 解析期间内存占用增加约 2.5KB/类（实测 8.1 万个类约 200MB，1G 堆内存可正常处理），超大输入建议增大 JVM 堆内存
- 记录方法处理耗时的文件改为缓冲写入，解析异常中止时已写内容可能丢失（正常执行完毕后内容完整）

### 1.35.4. jmod 文件优先使用 Java 方式解析

- 解析 .jmod 文件时，优先使用 Java 代码直接读取并合并其中的 classes/ 目录，不调用 jmod 程序，速度更快
- 仅当 Java 方式出现异常时，回退到使用 jmod.program.path 指定的 jmod 程序按原有方式解压
- jmod.program.path 仅在回退方式下需要；Java 方式不依赖该参数
