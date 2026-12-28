/**
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.service;

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.ObjectMapper;
import jakarta.annotation.PreDestroy;
import org.graalvm.polyglot.Context;
import org.graalvm.polyglot.EnvironmentAccess;
import org.graalvm.polyglot.HostAccess;
import org.graalvm.polyglot.PolyglotException;
import org.graalvm.polyglot.ResourceLimits;
import org.graalvm.polyglot.Source;
import org.graalvm.polyglot.Value;
import org.springframework.stereotype.Service;
import org.webjars.WebJarVersionLocator;

import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.util.Map;

/**
 * Evaluates <a href="https://mathjs.org">Math.js</a> expressions inside a sandboxed GraalJS context.
 * <p>
 * The Math.js bundle is loaded once from the {@code org.webjars.npm:mathjs} dependency. The context has no host
 * (Java), IO, thread, or native access, evaluation is bounded by a statement limit, and the Math.js functions able
 * to create code or alter the engine ({@code import}, {@code createUnit}, {@code evaluate}, {@code parse},
 * {@code simplify}, {@code derivative}, ...) are disabled, as recommended by the Math.js security documentation.
 * </p>
 */
@Service
public class MathJsService {
    private static final String MATHJS_RESOURCE = "/META-INF/resources/webjars/mathjs/%s/lib/browser/math.js";
    private static final String JS = "js";
    // Budget of JS statements per call (limits are reset before loading Math.js and before each evaluation)
    private static final long STATEMENT_LIMIT = 50_000_000L;

    /**
     * Builds a restricted Math.js instance, and returns the function (expression, scopeJson) -> result.
     */
    private static final String BOOTSTRAP = """
        (function () {
            const limitedMath = math.create(math.all);
            const limitedEvaluate = limitedMath.evaluate;
            const limitedFormat = limitedMath.format;
            const disabled = ['import', 'createUnit', 'reviver', 'evaluate', 'parse', 'simplify', 'derivative', 'resolve'];
            const replacements = {};
            for (const name of disabled) {
                replacements[name] = function () { throw new Error('Function ' + name + ' is disabled'); };
            }
            limitedMath.import(replacements, { override: true });
            return function (expression, scopeJson) {
                const result = limitedEvaluate(expression, JSON.parse(scopeJson));
                return typeof result === 'number' ? result : limitedFormat(result);
            };
        })()
        """;

    private final ObjectMapper objectMapper;
    private final Context context;
    private final Value evaluator;

    public MathJsService(ObjectMapper objectMapper) {
        this.objectMapper = objectMapper;
        this.context = Context.newBuilder(JS)
            .allowHostAccess(HostAccess.NONE)
            .allowIO(false)
            .allowCreateThread(false)
            .allowNativeAccess(false)
            .allowCreateProcess(false)
            .allowEnvironmentAccess(EnvironmentAccess.NONE)
            .resourceLimits(ResourceLimits.newBuilder().statementLimit(STATEMENT_LIMIT, null).build())
            .option("engine.WarnInterpreterOnly", "false")
            .build();
        this.context.eval(Source.create(JS, loadMathJs()));
        this.evaluator = this.context.eval(JS, BOOTSTRAP);
    }

    /**
     * Evaluates a Math.js expression.
     *
     * @param expression the Math.js expression, e.g. {@code "(a + b) / 2 * sqrt(c)"}
     * @param variables  the variables available in the expression
     * @return the numeric result of the expression
     * @throws MathJsEvaluationException if the expression is invalid, does not return a finite number, or exceeds
     *                                   the allowed resources
     */
    public synchronized double evaluate(String expression, Map<String, Double> variables) {
        if (expression == null || expression.isBlank()) {
            throw new MathJsEvaluationException("Empty expression", null);
        }
        try {
            context.resetLimits();
            Value result = evaluator.execute(expression, objectMapper.writeValueAsString(variables == null ? Map.of() : variables));
            if (!result.isNumber()) {
                throw new MathJsEvaluationException("Expression does not evaluate to a number: " + result, null);
            }
            double value = result.asDouble();
            if (!Double.isFinite(value)) {
                throw new MathJsEvaluationException("Expression evaluates to a non finite value: " + value, null);
            }
            return value;
        } catch (PolyglotException e) {
            throw new MathJsEvaluationException("Invalid expression '" + expression + "': " + e.getMessage(), e);
        } catch (JsonProcessingException e) {
            throw new MathJsEvaluationException("Invalid variables: " + e.getMessage(), e);
        }
    }

    @PreDestroy
    void close() {
        context.close(true);
    }

    private static String loadMathJs() {
        String resource = String.format(MATHJS_RESOURCE, new WebJarVersionLocator().version("mathjs"));
        try (InputStream is = MathJsService.class.getResourceAsStream(resource)) {
            if (is == null) {
                throw new IllegalStateException("Math.js bundle not found on the classpath: " + resource);
            }
            return new String(is.readAllBytes(), StandardCharsets.UTF_8);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    public static class MathJsEvaluationException extends RuntimeException {
        public MathJsEvaluationException(String message, Throwable cause) {
            super(message, cause);
        }
    }
}
