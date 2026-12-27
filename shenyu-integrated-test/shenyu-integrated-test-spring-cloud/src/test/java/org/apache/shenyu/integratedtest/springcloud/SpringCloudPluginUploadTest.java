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

package org.apache.shenyu.integratedtest.springcloud;

import okhttp3.MediaType;
import okhttp3.MultipartBody;
import okhttp3.RequestBody;
import okhttp3.Response;
import okhttp3.ResponseBody;
import org.apache.shenyu.integratedtest.common.helper.HttpHelper;
import org.junit.jupiter.api.Test;

import java.io.IOException;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

public class SpringCloudPluginUploadTest extends SpringCloudFixtureTest {

    @Test
    public void testUploadFile() throws IOException {
        assertEquals("1.txt", upload("1.txt"));
    }

    @Test
    public void testUploadEscapesFilename() throws IOException {
        assertEquals("report&amp;draft.txt", upload("report&draft.txt"));
    }

    private String upload(final String filename) throws IOException {
        RequestBody fileBody = RequestBody.create(MediaType.parse("text/plain"), "111");
        MultipartBody requestBody = new MultipartBody.Builder()
                .setType(MultipartBody.FORM)
                .addFormDataPart("file", filename, fileBody)
                .build();
        try (Response response = HttpHelper.INSTANCE.postGatewayForResponse("/springcloud/upload/file", requestBody)) {
            assertEquals(200, response.code(), "Upload should return HTTP 200");
            ResponseBody body = response.body();
            assertNotNull(body);
            return body.string();
        }
    }
}
