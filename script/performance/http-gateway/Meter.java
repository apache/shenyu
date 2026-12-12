/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

import com.sun.management.OperatingSystemMXBean;
import com.sun.management.ThreadMXBean;

import java.io.PrintWriter;
import java.lang.management.GarbageCollectorMXBean;
import java.lang.management.ManagementFactory;
import java.util.List;

/** Sample only the fixture JVM. No gateway or Admin dependencies. */
public final class Meter {
    private Meter() {
    }

    public static void premain(final String options) {
        Thread sampler = new Thread(Meter::sample, "benchmark-meter");
        sampler.setDaemon(true);
        sampler.start();
    }

    private static void sample() {
        ThreadMXBean threads = ManagementFactory.getPlatformMXBean(ThreadMXBean.class);
        OperatingSystemMXBean os = ManagementFactory.getPlatformMXBean(OperatingSystemMXBean.class);
        List<GarbageCollectorMXBean> collectors = ManagementFactory.getGarbageCollectorMXBeans();
        try (PrintWriter out = new PrintWriter("/tmp/benchmark.csv")) {
            while (true) {
                long gc = collectors.stream().mapToLong(GarbageCollectorMXBean::getCollectionTime).sum();
                long used = ManagementFactory.getMemoryMXBean().getHeapMemoryUsage().getUsed();
                out.println(System.currentTimeMillis() + "," + os.getProcessCpuTime() + ","
                        + threads.getTotalThreadAllocatedBytes() + "," + gc + "," + used);
                out.flush();
                Thread.sleep(100);
            }
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
        } catch (java.io.IOException ex) {
            throw new IllegalStateException(ex);
        }
    }
}
