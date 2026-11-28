package com.adrninistrator.javacg2.extensions.annotationattributes;

import org.apache.bcel.classfile.ElementValuePair;

/**
 * @author adrninistrator
 * @date 2022/8/28
 * @description: 对注解属性的元素值进行格式化的接口
 * <p>
 * 并行解析（parse.thread.num 大于1）时，本接口的实现类会在多个分片解析线程中被并发调用，
 * 需要保证线程安全（建议实现为无实例可变状态的纯函数；入参为方法级对象，仅依赖入参的实现天然线程安全）
 */
public interface AnnotationAttributesFormatterInterface {

    String format(ElementValuePair elementValuePair);
}
