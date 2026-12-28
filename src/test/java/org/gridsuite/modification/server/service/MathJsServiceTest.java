/**
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import com.fasterxml.jackson.databind.ObjectMapper;
import org.gridsuite.modification.server.service.MathJsService.MathJsEvaluationException;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

class MathJsServiceTest {
    private static MathJsService mathJsService;

    @BeforeAll
    static void setUp() {
        mathJsService = new MathJsService(new ObjectMapper());
    }

    @AfterAll
    static void tearDown() {
        mathJsService.close();
    }

    @Test
    void testEvaluateWithVariables() {
        assertEquals(10.0, mathJsService.evaluate("(a + b) / 2 * sqrt(c)", Map.of("a", 4.0, "b", 6.0, "c", 4.0)), 1e-9);
        assertEquals(3.0, mathJsService.evaluate("max(1, 2, 3)", null), 1e-9);
    }

    @Test
    void testDisabledFunctions() {
        assertThrows(MathJsEvaluationException.class, () -> mathJsService.evaluate("import({f: 1})", Map.of()));
        assertThrows(MathJsEvaluationException.class, () -> mathJsService.evaluate("evaluate('1 + 1')", Map.of()));
    }

    @Test
    void testInvalidExpressions() {
        assertThrows(MathJsEvaluationException.class, () -> mathJsService.evaluate(" ", Map.of()));
        assertThrows(MathJsEvaluationException.class, () -> mathJsService.evaluate("1 +", Map.of()));
        assertThrows(MathJsEvaluationException.class, () -> mathJsService.evaluate("unknownVariable * 2", Map.of()));
        assertThrows(MathJsEvaluationException.class, () -> mathJsService.evaluate("1 / 0", Map.of()));
        assertThrows(MathJsEvaluationException.class, () -> mathJsService.evaluate("[1, 2]", Map.of()));
    }
}
