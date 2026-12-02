/*
  Copyright (c) 2026, RTE (http://www.rte-france.com)
  This Source Code Form is subject to the terms of the Mozilla Public
  License, v. 2.0. If a copy of the MPL was not distributed with this
  file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */
package org.gridsuite.modification.server.search;

import com.fasterxml.jackson.core.type.TypeReference;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.powsybl.iidm.network.IdentifiableType;
import com.powsybl.iidm.network.extensions.ConnectablePosition;
import org.gridsuite.modification.ModificationType;
import org.gridsuite.modification.ReactiveVariationMode;
import org.gridsuite.modification.VariationMode;
import org.gridsuite.modification.VariationType;
import org.gridsuite.modification.dto.*;
import org.gridsuite.modification.dto.byfilter.assignment.DoubleAssignmentInfos;
import org.gridsuite.modification.dto.byfilter.equipmentfield.GeneratorField;
import org.gridsuite.modification.dto.tabular.TabularModificationInfos;

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
import java.util.function.IntFunction;
import java.util.stream.IntStream;
import java.util.zip.GZIPInputStream;
import java.util.zip.GZIPOutputStream;

import static org.gridsuite.modification.dto.OperationalLimitsGroupInfos.Applicability.SIDE1;
import static org.gridsuite.modification.dto.OperationalLimitsGroupInfos.Applicability.SIDE2;

/**
 * A set of about 20 000 modifications to search in, most of them large line and transformer modifications, stored
 * in {@value #RESOURCE}.
 *
 * <p>Root modifications, in this order:
 * <ul>
 *     <li>4 000 line modifications {@code LINE_M_00000..03999}, with limits and properties</li>
 *     <li>3 000 two windings transformer modifications {@code TWT_M_00000..02999}, with a ratio tap changer and limits</li>
 *     <li>4 tabular line modifications of 1 500 lines {@code LINE_TAB_{t}_00000..01499}</li>
 *     <li>3 tabular transformer modifications of 1 000 transformers {@code TWT_TAB_{t}_00000..00999}</li>
 *     <li>1 000 line creations {@code LINE_C_00000..00999}, 500 transformer creations {@code TWT_C_00000..00499}</li>
 *     <li>20 composite modifications of 50 generator, load and line modifications {@code GEN_CO_{c}_..}, {@code LOAD_CO_{c}_..}, {@code LINE_CO_{c}_..}</li>
 *     <li>400 generator modifications {@code GEN_M_..}, 400 load modifications {@code LOAD_M_..}, 100 line deletions {@code LINE_D_..}, 100 line operating status modifications {@code LINE_OS_..}</li>
 *     <li>modifications by filter: generators by assignment through {@link #ID_LIST_FILTER} and {@link #CRITERIA_FILTER},
 *     load and generator scalings, a generation dispatch, groovy scripts</li>
 * </ul>
 *
 * @author Mohamed Ben-Rejeb <mohamed.ben-rejeb at rte-france.com>
 */
public final class ModificationSearchDataset {

    public static final String RESOURCE = "/search/modifications-search-dataset.json.gz";

    /**
     * A filter listing the generators {@code GEN_F_0..9}
     */
    public static final UUID ID_LIST_FILTER = UUID.fromString("0f0f0f0f-0000-0000-0000-000000000001");
    /**
     * A filter on criteria selecting generators
     */
    public static final UUID CRITERIA_FILTER = UUID.fromString("0f0f0f0f-0000-0000-0000-000000000002");
    /**
     * A filter on criteria selecting loads
     */
    public static final UUID LOAD_CRITERIA_FILTER = UUID.fromString("0f0f0f0f-0000-0000-0000-000000000003");

    private ModificationSearchDataset() {
    }

    private static <T> AttributeModification<T> set(T value) {
        return new AttributeModification<>(value, OperationType.SET);
    }

    private static String id(String prefix, int i) {
        return String.format("%s_%05d", prefix, i);
    }

    private static List<FreePropertyInfos> properties(int i) {
        return List.of(FreePropertyInfos.builder().name("owner").value("RTE_" + i % 7).added(true).build(),
            FreePropertyInfos.builder().name("region").value("R" + i % 12).added(true).build());
    }

    private static OperationalLimitsGroupModificationInfos limitsGroupModification(String groupId, OperationalLimitsGroupInfos.Applicability side, int i) {
        return OperationalLimitsGroupModificationInfos.builder()
            .id(groupId)
            .applicability(side)
            .modificationType(OperationalLimitsGroupModificationType.ADD)
            .limitsProperties(List.of(new LimitsPropertyInfos("season", "winter")))
            .currentLimits(CurrentLimitsModificationInfos.builder()
                .permanentLimit(1000. + i % 500)
                .temporaryLimits(IntStream.range(0, 3).mapToObj(t -> CurrentTemporaryLimitModificationInfos.builder()
                    .modificationType(TemporaryLimitModificationType.ADD)
                    .name(set("IT" + (t + 1) * 5))
                    .acceptableDuration(set((t + 1) * 300))
                    .value(set(1200. + 100 * t + i % 100))
                    .build()).toList())
                .build())
            .build();
    }

    private static OperationalLimitsGroupInfos limitsGroup(String groupId, OperationalLimitsGroupInfos.Applicability side, int i) {
        return OperationalLimitsGroupInfos.builder()
            .id(groupId)
            .applicability(side)
            .limitsProperties(List.of())
            .currentLimits(CurrentLimitsInfos.builder()
                .permanentLimit(1000. + i % 500)
                .temporaryLimits(IntStream.range(0, 2).mapToObj(t -> CurrentTemporaryLimitCreationInfos.builder()
                    .name("IT" + (t + 1) * 10).acceptableDuration((t + 1) * 600).value(1300. + 100 * t).build()).toList())
                .build())
            .build();
    }

    private static List<TapChangerStepCreationInfos> steps(int count) {
        return IntStream.range(0, count).mapToObj(s -> TapChangerStepCreationInfos.builder()
            .index(s).rho(0.9 + s * 0.02).r(0.1 * s).x(0.2 * s).g(0).b(0).alpha(0).build()).toList();
    }

    /**
     * @param withLimits a modification of a tabular holds fewer attributes
     */
    static LineModificationInfos lineModification(String lineId, int i, boolean withLimits) {
        var builder = LineModificationInfos.builder()
            .equipmentId(lineId)
            .equipmentName(set(lineId + " modified"))
            .r(set(1. + i % 10))
            .x(set(10. + i % 20))
            .b1(set(1e-6 * (i % 9)))
            .p1MeasurementValue(set(100. + i % 50))
            .p1MeasurementValidity(set(true))
            .q1MeasurementValue(set(10. + i % 5))
            .q1MeasurementValidity(set(true));
        if (withLimits) {
            builder.g1(set(0.))
                .g2(set(0.))
                .b2(set(1e-6 * (i % 7)))
                .voltageLevelId1(set("VL_" + i % 300))
                .voltageLevelId2(set("VL_" + (i + 1) % 300))
                .busOrBusbarSectionId1(set("BBS_" + i % 300 + "_1"))
                .busOrBusbarSectionId2(set("BBS_" + (i + 1) % 300 + "_1"))
                .connectionName1(set("feeder1_" + i))
                .connectionName2(set("feeder2_" + i))
                .connectionDirection1(set(ConnectablePosition.Direction.TOP))
                .connectionDirection2(set(ConnectablePosition.Direction.BOTTOM))
                .p2MeasurementValue(set(-100. - i % 50))
                .p2MeasurementValidity(set(true))
                .q2MeasurementValue(set(-10. - i % 5))
                .q2MeasurementValidity(set(true))
                .enableOLGModification(true)
                .operationalLimitsGroupsModificationType(OperationalLimitsGroupsModificationType.MODIFY)
                .operationalLimitsGroups(List.of(limitsGroupModification("WINTER", SIDE1, i), limitsGroupModification("SUMMER", SIDE2, i)))
                .properties(properties(i));
        }
        return builder.build();
    }

    static TwoWindingsTransformerModificationInfos transformerModification(String transformerId, int i, boolean withTapChanger) {
        var builder = TwoWindingsTransformerModificationInfos.builder()
            .equipmentId(transformerId)
            .equipmentName(set(transformerId + " modified"))
            .r(set(0.5 + i % 3))
            .x(set(20. + i % 15))
            .ratedU1(set(400.))
            .ratedU2(set(225.))
            .ratioTapChangerPositionMeasurement(set(i % 20))
            .ratioTapChangerToBeEstimated(set(true));
        if (withTapChanger) {
            builder.g(set(0.))
                .b(set(1e-6))
                .ratedS(set(600.))
                .ratioTapChanger(RatioTapChangerModificationInfos.builder()
                    .enabled(set(true))
                    .loadTapChangingCapabilities(set(true))
                    .regulating(set(true))
                    .targetV(set(225. + i % 10))
                    .targetDeadband(set(2.))
                    .lowTapPosition(set(0))
                    .tapPosition(set(i % 21))
                    .terminalRefConnectableId(set(transformerId))
                    .terminalRefConnectableType(set("TWO_WINDINGS_TRANSFORMER"))
                    .terminalRefConnectableVlId(set("VL_" + i % 300))
                    .steps(steps(21))
                    .build())
                .enableOLGModification(true)
                .operationalLimitsGroupsModificationType(OperationalLimitsGroupsModificationType.MODIFY)
                .operationalLimitsGroups(List.of(limitsGroupModification("DEFAULT", SIDE1, i)))
                .properties(properties(i));
        }
        return builder.build();
    }

    private static LineCreationInfos lineCreation(int i) {
        return LineCreationInfos.builder()
            .equipmentId(id("LINE_C", i))
            .equipmentName("new line " + i)
            .r(1.).x(10.).g1(0.).b1(0.).g2(0.).b2(0.)
            .voltageLevelId1("VL_" + i % 300).busOrBusbarSectionId1("BBS_" + i % 300 + "_1")
            .voltageLevelId2("VL_" + (i + 7) % 300).busOrBusbarSectionId2("BBS_" + (i + 7) % 300 + "_1")
            .connectionName1("c1_" + i).connectionName2("c2_" + i)
            .connectionDirection1(ConnectablePosition.Direction.TOP).connectionDirection2(ConnectablePosition.Direction.TOP)
            .connected1(true).connected2(true)
            .operationalLimitsGroups(List.of(limitsGroup("WINTER", SIDE1, i), limitsGroup("WINTER", SIDE2, i)))
            .selectedOperationalLimitsGroupId1("WINTER").selectedOperationalLimitsGroupId2("WINTER")
            .properties(properties(i))
            .build();
    }

    private static TwoWindingsTransformerCreationInfos transformerCreation(int i) {
        return TwoWindingsTransformerCreationInfos.builder()
            .equipmentId(id("TWT_C", i))
            .equipmentName("new transformer " + i)
            .r(0.5).x(20.).g(0.).b(0.).ratedU1(400.).ratedU2(225.).ratedS(600.)
            .voltageLevelId1("VL_" + i % 300).busOrBusbarSectionId1("BBS_" + i % 300 + "_1")
            .voltageLevelId2("VL_" + (i + 3) % 300).busOrBusbarSectionId2("BBS_" + (i + 3) % 300 + "_1")
            .connectionName1("c1_" + i).connectionName2("c2_" + i)
            .connected1(true).connected2(true)
            .ratioTapChanger(RatioTapChangerCreationInfos.builder()
                .lowTapPosition(0).tapPosition(10).regulating(false).loadTapChangingCapabilities(true)
                .targetV(225.).targetDeadband(2.)
                .steps(steps(21))
                .build())
            .operationalLimitsGroups(List.of(limitsGroup("DEFAULT", SIDE1, i)))
            .selectedOperationalLimitsGroupId1("DEFAULT")
            .build();
    }

    private static GeneratorModificationInfos generatorModification(String generatorId, int i) {
        return GeneratorModificationInfos.builder()
            .equipmentId(generatorId)
            .targetP(set(100. + i % 400))
            .targetV(set(400.))
            .voltageRegulationOn(set(true))
            .minP(set(0.))
            .maxP(set(900.))
            .build();
    }

    private static LoadModificationInfos loadModification(String loadId, int i) {
        return LoadModificationInfos.builder()
            .equipmentId(loadId)
            .p0(set(10. + i % 90))
            .q0(set(1. + i % 9))
            .build();
    }

    private static ModificationByAssignmentInfos generatorsAssignment(UUID filterId, double targetP) {
        return ModificationByAssignmentInfos.builder()
            .equipmentType(IdentifiableType.GENERATOR)
            .assignmentInfosList(List.of(DoubleAssignmentInfos.builder()
                .editedField(GeneratorField.ACTIVE_POWER_SET_POINT.name())
                .filters(List.of(FilterInfos.builder().id(filterId).build()))
                .value(targetP)
                .build()))
            .build();
    }

    private static ScalingVariationInfos variation(UUID filterId) {
        return ScalingVariationInfos.builder()
            .filters(List.of(FilterInfos.builder().id(filterId).build()))
            .variationMode(VariationMode.PROPORTIONAL)
            .reactiveVariationMode(ReactiveVariationMode.CONSTANT_Q)
            .variationValue(50.)
            .build();
    }

    private static <T extends ModificationInfos> List<ModificationInfos> times(int count, IntFunction<T> modification) {
        return IntStream.range(0, count).<ModificationInfos>mapToObj(modification).toList();
    }

    public static List<ModificationInfos> generate() {
        List<ModificationInfos> modifications = new ArrayList<>();
        modifications.addAll(times(4000, i -> lineModification(id("LINE_M", i), i, true)));
        modifications.addAll(times(3000, i -> transformerModification(id("TWT_M", i), i, true)));
        modifications.addAll(times(4, t -> TabularModificationInfos.builder()
            .modificationType(ModificationType.LINE_MODIFICATION)
            .csvFilename("lines_" + t + ".csv")
            .modifications(times(1500, i -> lineModification(id("LINE_TAB_" + t, i), i, false)))
            .build()));
        modifications.addAll(times(3, t -> TabularModificationInfos.builder()
            .modificationType(ModificationType.TWO_WINDINGS_TRANSFORMER_MODIFICATION)
            .csvFilename("transformers_" + t + ".csv")
            .modifications(times(1000, i -> transformerModification(id("TWT_TAB_" + t, i), i, false)))
            .build()));
        modifications.addAll(times(1000, ModificationSearchDataset::lineCreation));
        modifications.addAll(times(500, ModificationSearchDataset::transformerCreation));
        modifications.addAll(times(20, c -> CompositeModificationInfos.builder()
            .name("composite " + c)
            .modificationsInfos(IntStream.range(0, 50).<ModificationInfos>mapToObj(i -> switch (i % 3) {
                case 0 -> generatorModification(id("GEN_CO_" + c, i), i);
                case 1 -> loadModification(id("LOAD_CO_" + c, i), i);
                default -> lineModification(id("LINE_CO_" + c, i), i, false);
            }).toList())
            .build()));
        modifications.addAll(times(400, i -> generatorModification(id("GEN_M", i), i)));
        modifications.addAll(times(400, i -> loadModification(id("LOAD_M", i), i)));
        modifications.addAll(times(100, i -> EquipmentDeletionInfos.builder().equipmentId(id("LINE_D", i)).equipmentType(IdentifiableType.LINE).build()));
        modifications.addAll(times(100, i -> OperatingStatusModificationInfos.builder().equipmentId(id("LINE_OS", i))
            .action(OperatingStatusModificationInfos.ActionType.LOCKOUT).build()));
        modifications.add(generatorsAssignment(ID_LIST_FILTER, 150.));
        modifications.add(generatorsAssignment(CRITERIA_FILTER, 200.));
        modifications.add(LoadScalingInfos.builder().variationType(VariationType.DELTA_P).variations(List.of(variation(LOAD_CRITERIA_FILTER))).build());
        modifications.add(GeneratorScalingInfos.builder().variationType(VariationType.DELTA_P).variations(List.of(variation(CRITERIA_FILTER))).build());
        modifications.add(GenerationDispatchInfos.builder().lossCoefficient(20.).defaultOutageRate(0.).build());
        modifications.add(GroovyScriptInfos.builder().script("network.getLine('LINE_M_00000').getTerminal1().disconnect()").build());
        return modifications;
    }

    public static List<ModificationInfos> read(ObjectMapper mapper) throws IOException {
        try (InputStream inputStream = new GZIPInputStream(ModificationSearchDataset.class.getResourceAsStream(RESOURCE))) {
            return mapper.readValue(inputStream, new TypeReference<>() { });
        }
    }

    public static void write(ObjectMapper mapper, Path path) throws IOException {
        Files.createDirectories(path.getParent());
        try (OutputStream outputStream = new GZIPOutputStream(Files.newOutputStream(path))) {
            mapper.writerFor(new TypeReference<List<ModificationInfos>>() { }).writeValue(outputStream, generate());
        }
    }
}
