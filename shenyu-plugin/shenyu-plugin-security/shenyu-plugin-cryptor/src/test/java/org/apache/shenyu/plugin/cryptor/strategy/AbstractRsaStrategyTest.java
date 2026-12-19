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

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.MethodSource;

import javax.crypto.BadPaddingException;
import javax.crypto.IllegalBlockSizeException;
import javax.crypto.spec.OAEPParameterSpec;
import javax.crypto.spec.PSource;
import java.nio.charset.StandardCharsets;
import java.security.KeyPair;
import java.security.KeyPairGenerator;
import java.security.spec.AlgorithmParameterSpec;
import java.security.spec.InvalidKeySpecException;
import java.security.spec.MGF1ParameterSpec;
import java.util.Base64;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test case for {@link AbstractRsaStrategy}.
 *
 * <p>The base class is exercised through a strategy which declares its cipher the way the real
 * strategies do, so that the key handling, the encoding and the padding schemes are covered
 * independently of {@link RsaStrategy} and {@link RsaOaepStrategy}.</p>
 */
class AbstractRsaStrategyTest {

    private static final int KEY_BITS = 2048;

    /**
     * The bytes of one block of a 2048-bit key.
     */
    private static final int BLOCK_BYTES = KEY_BITS / Byte.SIZE;

    /**
     * PKCS#1 v1.5 leaves room for the modulus bytes minus the 11 bytes of its padding.
     */
    private static final int PKCS1_PLAINTEXT_LIMIT = BLOCK_BYTES - 11;

    /**
     * OAEP with SHA-256 leaves room for the modulus bytes minus two label bytes and two hashes.
     */
    private static final int OAEP_SHA256_PLAINTEXT_LIMIT = BLOCK_BYTES - 2 - 2 * 32;

    /**
     * The cipher of the legacy padding scheme, declared by the strategy which ships it.
     */
    private static final String PKCS1_TRANSFORMATION = new RsaStrategy().transformation();

    private static final String OAEP_TRANSFORMATION = "RSA/ECB/OAEPWithSHA-256AndMGF1Padding";

    private static final OAEPParameterSpec OAEP_PARAMS = new OAEPParameterSpec(
            "SHA-256", "MGF1", MGF1ParameterSpec.SHA256, PSource.PSpecified.DEFAULT);

    private static final String PLAINTEXT = "shenyu-网关";

    private static final String NOT_BASE64 = "not!!!base64";

    private static String publicKey;

    private static String privateKey;

    @BeforeAll
    static void generateKeyPair() throws Exception {
        KeyPairGenerator generator = KeyPairGenerator.getInstance("RSA");
        generator.initialize(KEY_BITS);
        KeyPair keyPair = generator.generateKeyPair();
        publicKey = Base64.getEncoder().encodeToString(keyPair.getPublic().getEncoded());
        privateKey = Base64.getEncoder().encodeToString(keyPair.getPrivate().getEncoded());
    }

    @Test
    void shouldEncryptToStandardBase64OfOneBlock() throws Exception {
        String encrypted = declared(PKCS1_TRANSFORMATION, null).encrypt(publicKey, PLAINTEXT);

        byte[] block = Base64.getDecoder().decode(encrypted);
        assertEquals(BLOCK_BYTES, block.length);
    }

    @ParameterizedTest
    @MethodSource("declarations")
    void shouldEncryptWithTheCipherTheStrategyDeclares(final String transformation, final AlgorithmParameterSpec params,
                                                       final CryptorStrategy strategyOfTheSameDeclaration) throws Exception {
        AbstractRsaStrategy strategy = declared(transformation, params);

        byte[] ciphertext = Base64.getDecoder().decode(strategy.encrypt(publicKey, PLAINTEXT));
        byte[] ciphertextOfTheSameDeclaration = Base64.getDecoder()
                .decode(strategyOfTheSameDeclaration.encrypt(publicKey, PLAINTEXT));

        assertEquals(PLAINTEXT, strategyOfTheSameDeclaration.decrypt(privateKey, ciphertext));
        assertEquals(PLAINTEXT, strategy.decrypt(privateKey, ciphertextOfTheSameDeclaration));
    }

    @Test
    void shouldEncryptWithTheParametersTheStrategyDeclares() throws Exception {
        // the same transformation, but a hash of another length for the mask generation function
        OAEPParameterSpec sha1Mgf1 = new OAEPParameterSpec("SHA-256", "MGF1", MGF1ParameterSpec.SHA1, PSource.PSpecified.DEFAULT);
        AbstractRsaStrategy strategy = declared(OAEP_TRANSFORMATION, sha1Mgf1);

        byte[] ciphertext = Base64.getDecoder().decode(strategy.encrypt(publicKey, PLAINTEXT));

        assertEquals(PLAINTEXT, strategy.decrypt(privateKey, ciphertext));
        // the parameters of another strategy do not decrypt it, so the declared ones reached the cipher
        assertThrows(BadPaddingException.class, () -> declared(OAEP_TRANSFORMATION, OAEP_PARAMS).decrypt(privateKey, ciphertext));
    }

    @Test
    void shouldRequireAPublicKeyToEncrypt() {
        // the private key is a PKCS#8 structure, which is not the X.509 structure of a public key
        assertThrows(InvalidKeySpecException.class, () -> declared(PKCS1_TRANSFORMATION, null).encrypt(privateKey, PLAINTEXT));
    }

    @Test
    void shouldRequireAPrivateKeyToDecrypt() throws Exception {
        byte[] ciphertext = Base64.getDecoder().decode(declared(PKCS1_TRANSFORMATION, null).encrypt(publicKey, PLAINTEXT));

        // the public key is an X.509 structure, which is not the PKCS#8 structure of a private key
        assertThrows(InvalidKeySpecException.class, () -> declared(PKCS1_TRANSFORMATION, null).decrypt(publicKey, ciphertext));
    }

    @ParameterizedTest
    @EnumSource(Operation.class)
    void shouldRejectAKeyWhichIsNotBase64(final Operation operation) {
        assertThrows(IllegalArgumentException.class,
                () -> operation.apply(declared(PKCS1_TRANSFORMATION, null), NOT_BASE64, PLAINTEXT));
    }

    @ParameterizedTest
    @MethodSource("limits")
    void shouldEncryptPlaintextUpToTheLimitOfTheModulus(final String transformation, final AlgorithmParameterSpec params,
                                                        final int plaintextLimit) throws Exception {
        AbstractRsaStrategy strategy = declared(transformation, params);
        String plaintext = "x".repeat(plaintextLimit);

        String encrypted = strategy.encrypt(publicKey, plaintext);

        assertEquals(plaintext, strategy.decrypt(privateKey, Base64.getDecoder().decode(encrypted)));
    }

    @ParameterizedTest
    @MethodSource("limits")
    void shouldRejectPlaintextBeyondTheLimitOfTheModulus(final String transformation, final AlgorithmParameterSpec params,
                                                         final int plaintextLimit) {
        AbstractRsaStrategy strategy = declared(transformation, params);
        String plaintext = "x".repeat(plaintextLimit + 1);

        assertThrows(IllegalBlockSizeException.class, () -> strategy.encrypt(publicKey, plaintext));
    }

    static Stream<Arguments> declarations() {
        return Stream.of(
                Arguments.of(PKCS1_TRANSFORMATION, null, new RsaStrategy()),
                Arguments.of(OAEP_TRANSFORMATION, OAEP_PARAMS, new RsaOaepStrategy()));
    }

    static Stream<Arguments> limits() {
        return Stream.of(
                Arguments.of(PKCS1_TRANSFORMATION, null, PKCS1_PLAINTEXT_LIMIT),
                Arguments.of(OAEP_TRANSFORMATION, OAEP_PARAMS, OAEP_SHA256_PLAINTEXT_LIMIT));
    }

    private static AbstractRsaStrategy declared(final String transformation, final AlgorithmParameterSpec params) {
        return new DeclaringStrategy(transformation, params);
    }

    /**
     * An RSA strategy which only declares its cipher, as the real strategies do.
     */
    private static final class DeclaringStrategy extends AbstractRsaStrategy {

        private final String transformation;

        private final AlgorithmParameterSpec params;

        private DeclaringStrategy(final String transformation, final AlgorithmParameterSpec params) {
            this.transformation = transformation;
            this.params = params;
        }

        @Override
        protected String transformation() {
            return transformation;
        }

        @Override
        protected AlgorithmParameterSpec params() {
            return params;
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
                return cryptor.decrypt(key, data.getBytes(StandardCharsets.UTF_8));
            }
        };

        abstract String apply(CryptorStrategy cryptor, String key, String data) throws Exception;
    }
}
