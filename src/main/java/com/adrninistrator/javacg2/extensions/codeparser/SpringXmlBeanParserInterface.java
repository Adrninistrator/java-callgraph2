package com.adrninistrator.javacg2.extensions.codeparser;

import com.adrninistrator.javacg2.dto.spring.SpringBeanInXml;

import java.util.List;

/**
 * @author adrninistrator
 * @date 2023/3/13
 * @description: 对Spring XML文件中的bean解析的接口
 */
public interface SpringXmlBeanParserInterface extends JarEntryOtherFileParser {

    /**
     * 根据Spring Bean的id获取对应的类名
     * <p>
     * 并行解析（parse.thread.num 大于1）时，本方法会在分片解析线程中被并发调用（getBeanInXml() 方法在预处理及收尾阶段串行执行），
     * 需要保证线程安全（入参为不可变字符串，仅依赖入参、无实例可变状态的实现天然线程安全）
     *
     * @param beanId
     * @return
     */
    String getBeanClass(String beanId);

    /**
     * 获取XML中定义的Spring Bean信息
     *
     * @return
     */
    List<SpringBeanInXml> getBeanInXml();
}
