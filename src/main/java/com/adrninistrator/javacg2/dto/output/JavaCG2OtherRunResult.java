package com.adrninistrator.javacg2.dto.output;

import java.util.Collections;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * @author adrninistrator
 * @date 2024/11/4
 * @description: 其他执行结果
 */
public class JavaCG2OtherRunResult {

    // 栈桢信息快照数量超过允许的最大数量的方法Set，使用线程安全的Set，支持并行解析时多线程写入
    private final Set<String> frameSnapshotNumExceedMethodSet = ConcurrentHashMap.newKeySet();

    public void addFrameSnapshotNumExceedMethod(String frameSnapshotNumExceedMethod) {
        frameSnapshotNumExceedMethodSet.add(frameSnapshotNumExceedMethod);
    }

    public void addFrameSnapshotNumExceedMethodSet(Set<String> frameSnapshotNumExceedMethodSet) {
        this.frameSnapshotNumExceedMethodSet.addAll(frameSnapshotNumExceedMethodSet);
    }

    public Set<String> getFrameSnapshotNumExceedMethodSetReadOnly() {
        return Collections.unmodifiableSet(frameSnapshotNumExceedMethodSet);
    }
}
