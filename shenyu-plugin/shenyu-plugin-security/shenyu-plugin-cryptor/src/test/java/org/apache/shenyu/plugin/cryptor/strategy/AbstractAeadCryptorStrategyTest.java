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

package org.apache.shenyu.plugin.cryptor.strategy;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

import javax.crypto.AEADBadTagException;
import javax.crypto.Cipher;
import javax.crypto.spec.GCMParameterSpec;
import javax.crypto.spec.SecretKeySpec;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Base64;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test case for {@link AbstractAeadCryptorStrategy}.
 *
 * <p>The base class is exercised through a strategy which declares its cipher the way the real
 * strategies do, so that the nonce, the wire format and the key handling of the base class are
 * verified on their own.</p>
 */
class AbstractAeadCryptorStrategyTest {

    private static final int NONCE_LENGTH_BYTES = 12;

    private static final int TAG_LENGTH_BYTES = 16;

    private static final int TAG_LENGTH_BITS = 8 * TAG_LENGTH_BYTES;

    private static final String AES_TRANSFORMATION = "AES/GCM/NoPadding";

    private static final String AES_ALGORITHM = "AES";

    private static final String SM4_TRANSFORMATION = "SM4/GCM/NoPadding";

    private static final String SM4_ALGORITHM = "SM4";

    /**
     * A 16-byte secret, which AES-128 and SM4 both accept.
     */
    private static final String KEY = Base64.getEncoder().encodeToString("0123456789abcdef".getBytes(StandardCharsets.UTF_8));

    private static final String OTHER_KEY = Base64.getEncoder().encodeToString("fedcba9876543210".getBytes(StandardCharsets.UTF_8));

    private static final String PLAINTEXT = "shenyu-网关";

    private static final String LEGACY_COMPOUND_KEY = KEY + ":" + KEY;

    private final AbstractAeadCryptorStrategy strategy = new DeclaringStrategy(AES_TRANSFORMATION, AES_ALGORITHM);

    @ParameterizedTest
    @ValueSource(strings = {"", "x", "shenyu", "中文报文"})
    void shouldEmitNonceCiphertextAndTag(final String plaintext) throws Exception {
        byte[] wire = Base64.getDecoder().decode(strategy.encrypt(KEY, plaintext));

        int ciphertextLength = plaintext.getBytes(StandardCharsets.UTF_8).length;
        assertEquals(NONCE_LENGTH_BYTES + ciphertextLength + TAG_LENGTH_BYTES, wire.length);
    }

    @Test
    void shouldLayOutTheNonceInFrontOfTheCiphertextAndTheTag() throws Exception {
        byte[] wire = Base64.getDecoder().decode(strategy.encrypt(KEY, PLAINTEXT));

        // the cipher of the JDK reads the leading bytes as the nonce and the remaining ones as the ciphertext
        Cipher cipher = Cipher.getInstance(AES_TRANSFORMATION);
        cipher.init(Cipher.DECRYPT_MODE, new SecretKeySpec(Base64.getDecoder().decode(KEY), AES_ALGORITHM),
                new GCMParameterSpec(TAG_LENGTH_BITS, nonceOf(wire)));
        byte[] cipherAndTag = Arrays.copyOfRange(wire, NONCE_LENGTH_BYTES, wire.length);

        assertEquals(PLAINTEXT, new String(cipher.doFinal(cipherAndTag), StandardCharsets.UTF_8));
    }

    @Test
    void shouldDecryptAMessageLaidOutAsNonceCiphertextAndTag() throws Exception {
        byte[] nonce = "0123456789AB".getBytes(StandardCharsets.UTF_8);
        Cipher cipher = Cipher.getInstance(AES_TRANSFORMATION);
        cipher.init(Cipher.ENCRYPT_MODE, new SecretKeySpec(Base64.getDecoder().decode(KEY), AES_ALGORITHM),
                new GCMParameterSpec(TAG_LENGTH_BITS, nonce));
        byte[] cipherAndTag = cipher.doFinal(PLAINTEXT.getBytes(StandardCharsets.UTF_8));
        byte[] wire = ByteBuffer.allocate(nonce.length + cipherAndTag.length).put(nonce).put(cipherAndTag).array();

        assertEquals(PLAINTEXT, strategy.decrypt(KEY, wire));
    }

    @Test
    void shouldDrawAFreshNonceForEveryMessage() throws Exception {
        byte[] first = Base64.getDecoder().decode(strategy.encrypt(KEY, PLAINTEXT));
        byte[] second = Base64.getDecoder().decode(strategy.encrypt(KEY, PLAINTEXT));

        assertFalse(Arrays.equals(nonceOf(first), nonceOf(second)));
    }

    @ParameterizedTest
    @ValueSource(ints = {0, NONCE_LENGTH_BYTES - 1})
    void shouldRejectCiphertextShorterThanTheNonce(final int length) {
        IllegalArgumentException error = assertThrows(IllegalArgumentException.class, () -> strategy.decrypt(KEY, new byte[length]));

        assertEquals("invalid ciphertext: shorter than the 12-byte nonce prefix", error.getMessage());
    }

    @Test
    void shouldLeaveANonceOnlyCiphertextToTheTagCheck() {
        // the input is exactly as long as the nonce, so it passes the length guard of the strategy and
        // is rejected by the authentication of the cipher instead
        byte[] nonceOnly = new byte[NONCE_LENGTH_BYTES];

        assertThrows(AEADBadTagException.class, () -> strategy.decrypt(KEY, nonceOnly));
    }

    @ParameterizedTest
    @EnumSource(Operation.class)
    void shouldRejectTheLegacyCompoundKey(final Operation operation) throws Exception {
        // a real ciphertext, so that decrypting passes the length guard before the key is read
        String data = strategy.encrypt(KEY, PLAINTEXT);

        IllegalArgumentException error = assertThrows(IllegalArgumentException.class,
                () -> operation.apply(strategy, LEGACY_COMPOUND_KEY, data));

        assertEquals("invalid symmetric key: GCM expects a single base64(secret), "
                + "the legacy base64(secret):base64(iv) form is not accepted", error.getMessage());
    }

    @Test
    void shouldFailTheAuthenticationWithAnotherKey() throws Exception {
        byte[] ciphertext = Base64.getDecoder().decode(strategy.encrypt(KEY, PLAINTEXT));

        assertThrows(AEADBadTagException.class, () -> strategy.decrypt(OTHER_KEY, ciphertext));
    }

    @ParameterizedTest
    @MethodSource("sameDeclarations")
    void shouldEncryptWithTheCipherTheStrategyDeclares(final String transformation, final String algorithm,
                                                       final CryptorStrategy strategyOfTheSameDeclaration) throws Exception {
        AbstractAeadCryptorStrategy declared = new DeclaringStrategy(transformation, algorithm);

        byte[] ciphertext = Base64.getDecoder().decode(declared.encrypt(KEY, PLAINTEXT));
        byte[] ciphertextOfTheSameDeclaration = Base64.getDecoder().decode(strategyOfTheSameDeclaration.encrypt(KEY, PLAINTEXT));

        assertEquals(PLAINTEXT, strategyOfTheSameDeclaration.decrypt(KEY, ciphertext));
        assertEquals(PLAINTEXT, declared.decrypt(KEY, ciphertextOfTheSameDeclaration));
    }

    @ParameterizedTest
    @MethodSource("otherDeclarations")
    void shouldNotDecryptWithTheCipherOfAnotherStrategy(final String transformation, final String algorithm,
                                                        final CryptorStrategy strategyOfAnotherDeclaration) throws Exception {
        AbstractAeadCryptorStrategy declared = new DeclaringStrategy(transformation, algorithm);
        byte[] ciphertext = Base64.getDecoder().decode(declared.encrypt(KEY, PLAINTEXT));

        // the same secret bytes are used, so only the declared transformation tells the two ciphers apart
        assertThrows(AEADBadTagException.class, () -> strategyOfAnotherDeclaration.decrypt(KEY, ciphertext));
    }

    static Stream<Arguments> sameDeclarations() {
        return Stream.of(
                Arguments.of(AES_TRANSFORMATION, AES_ALGORITHM, new AesStrategy()),
                Arguments.of(SM4_TRANSFORMATION, SM4_ALGORITHM, new Sm4Strategy()));
    }

    static Stream<Arguments> otherDeclarations() {
        return Stream.of(
                Arguments.of(AES_TRANSFORMATION, AES_ALGORITHM, new Sm4Strategy()),
                Arguments.of(SM4_TRANSFORMATION, SM4_ALGORITHM, new AesStrategy()));
    }

    private static byte[] nonceOf(final byte[] wire) {
        return Arrays.copyOfRange(wire, 0, NONCE_LENGTH_BYTES);
    }

    /**
     * A symmetric strategy which only declares its cipher, as the real strategies do.
     */
    private static final class DeclaringStrategy extends AbstractAeadCryptorStrategy {

        private final String transformation;

        private final String algorithm;

        private DeclaringStrategy(final String transformation, final String algorithm) {
            this.transformation = transformation;
            this.algorithm = algorithm;
        }

        @Override
        protected String getTransformation() {
            return transformation;
        }

        @Override
        protected String getAlgorithm() {
            return algorithm;
        }
    }

    /**
     * Both directions of a cryptor strategy, so that a test can run against each of them.
     */
    private enum Operation {
        ENCRYPT {
            @Override
            String apply(final CryptorStrategy cryptor, final String key, final String data) throws Exception {
                return cryptor.encrypt(key, data);
            }
        },
        DECRYPT {
            @Override
            String apply(final CryptorStrategy cryptor, final String key, final String data) throws Exception {
                return cryptor.decrypt(key, Base64.getDecoder().decode(data));
            }
        };

        abstract String apply(CryptorStrategy cryptor, String key, String data) throws Exception;
    }
}
