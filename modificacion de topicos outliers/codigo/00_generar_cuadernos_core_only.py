import json
from hashlib import sha256
from pathlib import Path
from textwrap import dedent


PROJECT_ROOT = Path(r"C:\Users\bravo\OneDrive\Desktop\00_RECONSTRUCCION_METODO")
TARGET_ROOT = PROJECT_ROOT / "modificacion de topicos outliers"
CODE_DIR = TARGET_ROOT / "codigo"
OUTPUT_ROOT = TARGET_ROOT / "outputs"


CONFIGS = [
    {
        "order": 1,
        "channel": "CEO",
        "channel_slug": "ceo",
        "selected_k": 7,
        "reference_topic": 0,
        "input_protocol": "FinBERT Environmental AND unified 85-term dictionary",
        "assignments_rel": "02_ceo/outputs/06_seleccion_topicos_diccionario/expanded85_v1/mcs_100_mins_5_seed_42/k_07/ceo_asignaciones_k_07_provisionales.parquet",
        "diagnostic_rel": "02_ceo/outputs/06_seleccion_topicos_diccionario/expanded85_v1/mcs_100_mins_5_seed_42/k_07/ceo_diagnostico_topicos_k_07.csv",
        "comparison_rel": "02_ceo/outputs/06_seleccion_topicos_diccionario/expanded85_v1/mcs_100_mins_5_seed_42/ceo_comparacion_candidatos_5_7_9_coherencia.csv",
        "selection_config_rel": "02_ceo/outputs/06_seleccion_topicos_diccionario/expanded85_v1/mcs_100_mins_5_seed_42/ceo_seleccion_5_7_9_config.json",
        "selection_manifest_rel": "02_ceo/outputs/06_seleccion_topicos_diccionario/expanded85_v1/mcs_100_mins_5_seed_42/ceo_seleccion_5_7_9_manifest.json",
        "selection_run_rel": "02_ceo/outputs/06_seleccion_topicos_diccionario/expanded85_v1/mcs_100_mins_5_seed_42",
        "expected_hashes": {
            "assignments": "BCB684E87587A51BD57A8D77B9313775F08731761C3F5B655FE8738230EF5A11",
            "diagnostic": "B3A4B5D3393A420D973C82F5C1E1C79A1EDB64B58D464A7EDA5A7EAC01A82702",
            "comparison": "C34C7924F767A6725C921CC16CCBA2F95B87B9E1BDF2731D109179036E991F57",
            "selection_config": "75A6E52C6D20965FA3D3A84C814E060579A1FAAE6358FC8EA5673EC956A93B60",
            "selection_manifest": "D8BC860EFED8E32415AFC9241AEA60F891A1C10B321F3EB3C11FEFE031FB3B3F",
        },
        "expected": {
            "segments_input": 3465,
            "sentences_input": 3458,
            "firm_years_input": 1086,
            "firms_input": 206,
            "outlier_segments": 1113,
            "segments_core": 2352,
            "sentences_core": 2352,
            "firm_years_core": 901,
            "firms_core": 196,
            "firm_years_removed": 185,
        },
        "topic_labels_en": {
            0: "General environmental sustainability discourse",
            1: "Emissions targets and decarbonization",
            2: "Sustainable food systems and production",
            3: "Waste, recycling, and packaging",
            4: "Renewable energy and power generation",
            5: "Sustainable palm oil and deforestation",
            6: "Climate change risks and challenges",
        },
        "topic_labels_es": {
            0: "Discurso general de sostenibilidad ambiental",
            1: "Metas de emisiones y descarbonización",
            2: "Sistemas alimentarios y producción sostenibles",
            3: "Residuos, reciclaje y envases",
            4: "Energía renovable y generación eléctrica",
            5: "Aceite de palma sostenible y deforestación",
            6: "Riesgos y desafíos del cambio climático",
        },
        "topic_slugs": {
            0: "general_environmental_sustainability_discourse",
            1: "emissions_targets_decarbonization",
            2: "sustainable_food_systems_production",
            3: "waste_recycling_packaging",
            4: "renewable_energy_power",
            5: "sustainable_palm_oil_deforestation",
            6: "climate_change_risks_challenges",
        },
    },
    {
        "order": 2,
        "channel": "Facebook",
        "channel_slug": "facebook",
        "selected_k": 5,
        "reference_topic": 1,
        "input_protocol": "FinBERT Environmental AND unified 85-term dictionary",
        "assignments_rel": "03_facebook/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/k_05/facebook_asignaciones_k_05_provisionales.parquet",
        "diagnostic_rel": "03_facebook/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/k_05/facebook_diagnostico_topicos_k_05.csv",
        "comparison_rel": "03_facebook/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/facebook_comparacion_candidatos_5_7_coherencia.csv",
        "selection_config_rel": "03_facebook/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/facebook_seleccion_5_7_config.json",
        "selection_manifest_rel": "03_facebook/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/facebook_seleccion_5_7_manifest.json",
        "selection_run_rel": "03_facebook/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42",
        "expected_hashes": {
            "assignments": "867A9C2CBE9B6882F050AE59296F0E1A88357161920297A5B9C5C516A2BB399C",
            "diagnostic": "BEF175868737A51E31501B18F5E993B68B3BB187D31F82CC512994CAF545965D",
            "comparison": "E1E52D841C9236B68144A9AEE676769620DBCE8774CA56303D12DCCAAE8C5435",
            "selection_config": "18236CF9E0487BE11E90957C7F993957ED85846F5F0C536E692A8A0BD1E95BFE",
            "selection_manifest": "CB9ED301190A7DB47D9B18FFC2BA54B590E283C5D0193621EB752D8648FF2065",
        },
        "expected": {
            "segments_input": 3078,
            "sentences_input": 3077,
            "firm_years_input": 546,
            "firms_input": 79,
            "outlier_segments": 787,
            "segments_core": 2291,
            "sentences_core": 2290,
            "firm_years_core": 455,
            "firms_core": 76,
            "firm_years_removed": 91,
        },
        "topic_labels_en": {
            0: "Sustainable food systems and food waste",
            1: "General environmental sustainability discourse",
            2: "Circular packaging, plastics, and recycling",
            3: "Sustainable textiles and responsible sourcing",
            4: "Renewable energy and solar power",
        },
        "topic_labels_es": {
            0: "Sistemas alimentarios sostenibles y desperdicio de alimentos",
            1: "Discurso general de sostenibilidad ambiental",
            2: "Envases circulares, plásticos y reciclaje",
            3: "Textiles sostenibles y abastecimiento responsable",
            4: "Energía renovable y energía solar",
        },
        "topic_slugs": {
            0: "sustainable_food_systems_food_waste",
            1: "general_environmental_sustainability_discourse",
            2: "circular_packaging_plastics_recycling",
            3: "sustainable_textiles_responsible_sourcing",
            4: "renewable_energy_solar_power",
        },
    },
    {
        "order": 3,
        "channel": "Instagram",
        "channel_slug": "instagram",
        "selected_k": 5,
        "reference_topic": 1,
        "input_protocol": "FinBERT Environmental AND unified 85-term dictionary",
        "assignments_rel": "04_instagram/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/k_05/instagram_asignaciones_k_05_provisionales.parquet",
        "diagnostic_rel": "04_instagram/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/k_05/instagram_diagnostico_topicos_k_05.csv",
        "comparison_rel": "04_instagram/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/instagram_comparacion_candidatos_5_7_8_coherencia.csv",
        "selection_config_rel": "04_instagram/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/instagram_seleccion_5_7_8_config.json",
        "selection_manifest_rel": "04_instagram/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42/instagram_seleccion_5_7_8_manifest.json",
        "selection_run_rel": "04_instagram/outputs/05_seleccion_topicos/expanded85_v1/mcs_100_mins_5_seed_42",
        "expected_hashes": {
            "assignments": "331B02565F1A86A478C9C5EF0F8929434228BDB1A843DB7A16FD3DECEDCF6D12",
            "diagnostic": "AF46319145C340E5BD699AF3897BE5DD9B780174F7BBB0EA9B75B4CF6B2570C3",
            "comparison": "A775CD46F6716645836B06FCDA38BCB08F5A1711D05CDE7BF35EA157EDCD8E80",
            "selection_config": "2378CC20D6D1C5F5EDA94F26F85D6962371B5089BDEA2BD9E22547A153B9A641",
            "selection_manifest": "5269123634020E523EEFE8480F531AE201F1111C413C42DB9E1EDF20C82E3FA7",
        },
        "expected": {
            "segments_input": 2603,
            "sentences_input": 2596,
            "firm_years_input": 381,
            "firms_input": 83,
            "outlier_segments": 683,
            "segments_core": 1920,
            "sentences_core": 1913,
            "firm_years_core": 352,
            "firms_core": 82,
            "firm_years_removed": 29,
        },
        "topic_labels_en": {
            0: "Waste reduction, circular packaging, and food waste",
            1: "General environmental sustainability discourse",
            2: "Sustainable materials and responsible sourcing",
            3: "Branded sustainability and product innovation",
            4: "Plant-based foods and sustainable diets",
        },
        "topic_labels_es": {
            0: "Reducción de residuos, envases circulares y desperdicio alimentario",
            1: "Discurso general de sostenibilidad ambiental",
            2: "Materiales sostenibles y abastecimiento responsable",
            3: "Sostenibilidad de marca e innovación de productos",
            4: "Alimentos de origen vegetal y dietas sostenibles",
        },
        "topic_slugs": {
            0: "waste_reduction_circular_packaging_food_waste",
            1: "general_environmental_sustainability_discourse",
            2: "sustainable_materials_responsible_sourcing",
            3: "branded_sustainability_product_innovation",
            4: "plant_based_foods_sustainable_diets",
        },
    },
]


def lines(text):
    return dedent(text).strip("\n").splitlines(keepends=True)


def markdown(text):
    return {"cell_type": "markdown", "metadata": {}, "source": lines(text)}


def code(text):
    return {
        "cell_type": "code",
        "execution_count": None,
        "metadata": {},
        "outputs": [],
        "source": lines(text),
    }


def notebook_for(cfg):
    cfg_json = json.dumps(cfg, ensure_ascii=False, separators=(",", ":"))
    cells = [
        markdown(
            f"""
            # {cfg['channel']} — tópicos core-only sin outliers HDBSCAN

            Este cuaderno reconstruye las proporciones temáticas usando exclusivamente segmentos con asignación
            original de HDBSCAN. Los segmentos con etiqueta `-1` se eliminan antes de agregar por oración y
            empresa-año. No se utiliza similitud coseno, probabilidades HDBSCAN ni reasignación posterior.

            **Solución temática conservada:** k = {cfg['selected_k']}.
            **Referencia:** T{cfg['reference_topic']} — {cfg['topic_labels_en'][cfg['reference_topic']]}.
            """
        ),
        markdown(
            """
            ## Reglas de ejecución

            1. Ejecutar las celdas en orden.
            2. No se reejecutan FinBERT, diccionario, embeddings, UMAP, HDBSCAN ni BERTopic.
            3. La única asignación válida es `topic_before_outlier_assignment`.
            4. Todas las filas con valor `-1` se eliminan del corpus analítico.
            5. Los documentos sin segmentos core quedan fuera del panel temático y de sus regresiones.
            6. Cada oración original aporta un peso total de uno, aunque haya sido fragmentada.
            7. Las proporciones empresa-año deben sumar uno antes de guardar.
            8. Las salidas anteriores permanecen intactas; este cuaderno escribe únicamente en la carpeta nueva.
            """
        ),
        markdown("## 1. Cargar y verificar entradas congeladas"),
        code(
            rf"""
            from pathlib import Path
            from hashlib import sha256
            from importlib.metadata import version, PackageNotFoundError
            import json
            import os
            import platform
            import re

            import numpy as np
            import pandas as pd
            from IPython.display import display

            CFG = json.loads(r'''{cfg_json}''')
            PROJECT_ROOT = Path(r'C:\Users\bravo\OneDrive\Desktop\00_RECONSTRUCCION_METODO')
            MODIFICATION_ROOT = PROJECT_ROOT / 'modificacion de topicos outliers'
            DRY_RUN = os.environ.get('CORE_ONLY_DRY_RUN', '0') == '1'

            ASSIGNMENTS_PATH = PROJECT_ROOT / CFG['assignments_rel']
            TOPIC_DIAGNOSTIC_PATH = PROJECT_ROOT / CFG['diagnostic_rel']
            COMPARISON_PATH = PROJECT_ROOT / CFG['comparison_rel']
            SELECTION_CONFIG_PATH = PROJECT_ROOT / CFG['selection_config_rel']
            SELECTION_MANIFEST_PATH = PROJECT_ROOT / CFG['selection_manifest_rel']
            SELECTION_RUN_DIR = PROJECT_ROOT / CFG['selection_run_rel']
            FINAL_OUTPUT_DIR = (
                MODIFICATION_ROOT / 'outputs' / CFG['channel_slug']
                / f"k_{{CFG['selected_k']:02d}}_core_only_no_outliers_v1"
            )

            INPUT_PATHS = {{
                'assignments': ASSIGNMENTS_PATH,
                'diagnostic': TOPIC_DIAGNOSTIC_PATH,
                'comparison': COMPARISON_PATH,
                'selection_config': SELECTION_CONFIG_PATH,
                'selection_manifest': SELECTION_MANIFEST_PATH,
            }}

            def file_sha256(path, block_size=1024 * 1024):
                digest = sha256()
                with Path(path).open('rb') as handle:
                    while True:
                        block = handle.read(block_size)
                        if not block:
                            break
                        digest.update(block)
                return digest.hexdigest().upper()

            for key, path in INPUT_PATHS.items():
                if not path.exists():
                    raise FileNotFoundError(f'No se encontró: {{path}}')
                observed = file_sha256(path)
                expected = CFG['expected_hashes'][key]
                if observed != expected:
                    raise RuntimeError(
                        f'La huella SHA256 de {{path.name}} cambió.\n'
                        f'Esperada: {{expected}}\nObservada: {{observed}}'
                    )

            selection_manifest = json.loads(
                SELECTION_MANIFEST_PATH.read_text(encoding='utf-8')
            )
            for relative_name, expected_hash in selection_manifest.items():
                path = SELECTION_RUN_DIR / relative_name
                if not path.exists() or file_sha256(path) != expected_hash.upper():
                    raise RuntimeError(
                        f'El manifiesto de selección no coincide con {{relative_name}}.'
                    )

            if FINAL_OUTPUT_DIR.exists() and not DRY_RUN:
                raise FileExistsError(
                    f'La salida ya existe y no se sobrescribirá: {{FINAL_OUTPUT_DIR}}'
                )

            assignments = pd.read_parquet(ASSIGNMENTS_PATH).reset_index(drop=True)
            topic_diagnostic = pd.read_csv(TOPIC_DIAGNOSTIC_PATH)
            candidate_comparison = pd.read_csv(COMPARISON_PATH)
            selection_config = json.loads(
                SELECTION_CONFIG_PATH.read_text(encoding='utf-8')
            )

            required_columns = {{
                'segment_id', 'sentence_id', 'doc_id', 'RIC', 'Year',
                'Industry_Group', 'CompanyName', 'fragment_index',
                'n_fragments_sentence', 'topic_before_outlier_assignment',
            }}
            missing = required_columns.difference(assignments.columns)
            if missing:
                raise RuntimeError(f'Faltan columnas requeridas: {{sorted(missing)}}')

            expected = CFG['expected']
            assert len(assignments) == expected['segments_input']
            assert assignments['segment_id'].is_unique
            assert assignments['sentence_id'].nunique() == expected['sentences_input']
            assert assignments['doc_id'].nunique() == expected['firm_years_input']
            assert assignments['RIC'].nunique() == expected['firms_input']
            assert set(assignments['candidate_k'].astype(int).unique()) == {{CFG['selected_k']}}
            assert int((assignments['topic_before_outlier_assignment'] == -1).sum()) == expected['outlier_segments']

            packages = ['pandas', 'numpy', 'pyarrow']
            versions = {{'python': platform.python_version()}}
            for package in packages:
                try:
                    versions[package] = version(package)
                except PackageNotFoundError:
                    versions[package] = 'NO INSTALADO'

            print('Canal:', CFG['channel'])
            print('Entradas y manifiesto verificados correctamente.')
            print('Segmentos de entrada:', len(assignments))
            print('Segmentos -1 identificados:', expected['outlier_segments'])
            print('No se recalcularán modelos ni embeddings.')
            print('Salida prevista:', FINAL_OUTPUT_DIR)
            print('Modo de validación sin guardar:', DRY_RUN)
            """
        ),
        markdown("## 2. Conservar etiquetas y referencia temática"),
        code(
            r"""
            TOPIC_LABELS_EN = {int(k): v for k, v in CFG['topic_labels_en'].items()}
            TOPIC_LABELS_ES = {int(k): v for k, v in CFG['topic_labels_es'].items()}
            TOPIC_SLUGS = {int(k): v for k, v in CFG['topic_slugs'].items()}
            TOPIC_IDS = list(range(CFG['selected_k']))
            REFERENCE_TOPIC = int(CFG['reference_topic'])

            if set(TOPIC_LABELS_EN) != set(TOPIC_IDS):
                raise RuntimeError('Las etiquetas no cubren todos los tópicos.')
            if set(TOPIC_LABELS_ES) != set(TOPIC_IDS):
                raise RuntimeError('Las etiquetas en español están incompletas.')
            if set(TOPIC_SLUGS) != set(TOPIC_IDS):
                raise RuntimeError('Los slugs están incompletos.')
            if set(topic_diagnostic['Topic'].astype(int)) != set(TOPIC_IDS):
                raise RuntimeError('El diagnóstico no contiene exactamente los tópicos seleccionados.')

            def remove_numeric_descriptor_terms(value):
                terms = [term.strip() for term in str(value).split('|')]
                retained = [
                    term for term in terms
                    if term and not re.fullmatch(r'\d+', term)
                ]
                return ' | '.join(retained)

            topic_dictionary_base = topic_diagnostic.copy()
            topic_dictionary_base['Topic'] = topic_dictionary_base['Topic'].astype(int)
            topic_dictionary_base['topic_label_en'] = topic_dictionary_base['Topic'].map(TOPIC_LABELS_EN)
            topic_dictionary_base['topic_label_es'] = topic_dictionary_base['Topic'].map(TOPIC_LABELS_ES)
            topic_dictionary_base['topic_slug'] = topic_dictionary_base['Topic'].map(TOPIC_SLUGS)
            topic_dictionary_base['is_reference_topic'] = topic_dictionary_base['Topic'].eq(REFERENCE_TOPIC)
            if 'ctfidf_unigrams' in topic_dictionary_base.columns:
                topic_dictionary_base['reported_ctfidf_unigrams'] = (
                    topic_dictionary_base['ctfidf_unigrams'].apply(remove_numeric_descriptor_terms)
                )

            print('Solución temática conservada:', CFG['selected_k'], 'tópicos.')
            print('Referencia:', REFERENCE_TOPIC, TOPIC_LABELS_EN[REFERENCE_TOPIC])
            display_columns = [
                c for c in [
                    'Topic', 'topic_label_en', 'topic_label_es',
                    'is_reference_topic', 'reported_ctfidf_unigrams',
                    'npmi_unigram_mean', 'semantic_cohesion_mean',
                    'silhouette_cosine_mean'
                ] if c in topic_dictionary_base.columns
            ]
            display(topic_dictionary_base[display_columns])
            """
        ),
        markdown(
            """
            ## 3. Eliminar segmentos `-1`

            El filtro se aplica antes de cualquier agregación. No se leen ni utilizan `topic_provisional`,
            `assignment_similarity` o `assignment_margin` para construir el panel analítico.
            """
        ),
        code(
            r"""
            outlier_mask = assignments['topic_before_outlier_assignment'].eq(-1)
            core_segments = assignments.loc[~outlier_mask].copy().reset_index(drop=True)
            core_segments['topic_final_core'] = (
                core_segments['topic_before_outlier_assignment'].astype(int)
            )
            core_segments['topic_label_en'] = core_segments['topic_final_core'].map(TOPIC_LABELS_EN)
            core_segments['topic_label_es'] = core_segments['topic_final_core'].map(TOPIC_LABELS_ES)
            core_segments['topic_slug'] = core_segments['topic_final_core'].map(TOPIC_SLUGS)
            core_segments['assignment_status'] = 'original_hdbscan_assignment'

            if core_segments['topic_final_core'].eq(-1).any():
                raise RuntimeError('Persisten segmentos -1 después del filtro.')
            if set(core_segments['topic_final_core'].unique()) != set(TOPIC_IDS):
                raise RuntimeError('No están representados todos los tópicos seleccionados.')
            if not core_segments['topic_label_en'].notna().all():
                raise RuntimeError('Hay segmentos core sin etiqueta temática.')

            all_document_audit = (
                assignments
                .assign(is_outlier=outlier_mask)
                .groupby('doc_id', as_index=False)
                .agg(
                    RIC=('RIC', 'first'),
                    Year=('Year', 'first'),
                    Industry_Group=('Industry_Group', 'first'),
                    CompanyName=('CompanyName', 'first'),
                    total_segments=('segment_id', 'size'),
                    total_sentences=('sentence_id', 'nunique'),
                    outlier_segments=('is_outlier', 'sum'),
                )
            )
            retained_doc_ids = set(core_segments['doc_id'])
            excluded_documents = all_document_audit.loc[
                ~all_document_audit['doc_id'].isin(retained_doc_ids)
            ].copy()
            excluded_documents['exclusion_reason'] = 'all_segments_hdbscan_noise_minus_1'

            expected = CFG['expected']
            assert len(core_segments) == expected['segments_core']
            assert core_segments['sentence_id'].nunique() == expected['sentences_core']
            assert core_segments['doc_id'].nunique() == expected['firm_years_core']
            assert core_segments['RIC'].nunique() == expected['firms_core']
            assert len(excluded_documents) == expected['firm_years_removed']
            assert excluded_documents['outlier_segments'].eq(
                excluded_documents['total_segments']
            ).all()

            exclusion_summary = pd.DataFrame([
                {
                    'channel': CFG['channel'],
                    'segments_input': expected['segments_input'],
                    'outlier_segments_excluded': expected['outlier_segments'],
                    'core_segments_retained': len(core_segments),
                    'firm_years_input': expected['firm_years_input'],
                    'firm_years_excluded_all_noise': len(excluded_documents),
                    'firm_years_retained': core_segments['doc_id'].nunique(),
                    'firms_retained': core_segments['RIC'].nunique(),
                }
            ])

            print('Filtro core-only aplicado correctamente.')
            display(exclusion_summary)
            print('Primeros documentos eliminados por contener exclusivamente -1:')
            display(excluded_documents.head(10))
            """
        ),
        markdown("## 4. Agregar por oración original y por empresa-año"),
        code(
            r"""
            topic_share_columns = [f'topic_{topic_id}_share' for topic_id in TOPIC_IDS]

            segment_topic_matrix = pd.DataFrame(
                {
                    f'topic_{topic_id}_share': (
                        core_segments['topic_final_core'].to_numpy() == topic_id
                    ).astype(float)
                    for topic_id in TOPIC_IDS
                },
                index=core_segments.index,
            )
            segment_for_aggregation = pd.concat(
                [
                    core_segments[[
                        'segment_id', 'sentence_id', 'doc_id', 'RIC', 'Year',
                        'Industry_Group', 'CompanyName', 'fragment_index',
                        'n_fragments_sentence'
                    ]],
                    segment_topic_matrix,
                ],
                axis=1,
            )

            for column in ['doc_id', 'RIC', 'Year', 'Industry_Group', 'CompanyName']:
                maximum_values = (
                    segment_for_aggregation
                    .groupby('sentence_id')[column]
                    .nunique(dropna=False)
                    .max()
                )
                if maximum_values != 1:
                    raise RuntimeError(
                        f'Una oración contiene más de un valor para {column}.'
                    )

            sentence_metadata = (
                segment_for_aggregation
                .groupby('sentence_id', as_index=False)
                .agg(
                    doc_id=('doc_id', 'first'),
                    RIC=('RIC', 'first'),
                    Year=('Year', 'first'),
                    Industry_Group=('Industry_Group', 'first'),
                    CompanyName=('CompanyName', 'first'),
                    n_core_fragments=('segment_id', 'size'),
                    n_fragments_original=('n_fragments_sentence', 'first'),
                )
            )
            sentence_topic_shares = (
                segment_for_aggregation
                .groupby('sentence_id', as_index=False)[topic_share_columns]
                .mean()
            )
            sentence_topic_allocations = sentence_metadata.merge(
                sentence_topic_shares,
                on='sentence_id',
                how='inner',
                validate='one_to_one',
            )
            sentence_topic_allocations['topic_share_sum'] = (
                sentence_topic_allocations[topic_share_columns].sum(axis=1)
            )
            if not np.allclose(
                sentence_topic_allocations['topic_share_sum'], 1.0, atol=1e-12
            ):
                raise RuntimeError('Las asignaciones por oración no suman uno.')

            firm_year_metadata = (
                sentence_topic_allocations
                .groupby('doc_id', as_index=False)
                .agg(
                    RIC=('RIC', 'first'),
                    Year=('Year', 'first'),
                    Industry_Group=('Industry_Group', 'first'),
                    CompanyName=('CompanyName', 'first'),
                    n_classified_environmental_sentences=('sentence_id', 'size'),
                    n_core_segments=('n_core_fragments', 'sum'),
                )
            )
            firm_year_shares = (
                sentence_topic_allocations
                .groupby('doc_id', as_index=False)[topic_share_columns]
                .mean()
            )
            firm_year_topic_proportions = firm_year_metadata.merge(
                firm_year_shares,
                on='doc_id',
                how='inner',
                validate='one_to_one',
            )
            firm_year_topic_proportions['topic_share_sum'] = (
                firm_year_topic_proportions[topic_share_columns].sum(axis=1)
            )
            if not np.allclose(
                firm_year_topic_proportions['topic_share_sum'], 1.0, atol=1e-12
            ):
                raise RuntimeError('Las proporciones empresa-año no suman uno.')

            renamed_topic_columns = {
                f'topic_{topic_id}_share': f'T{topic_id}_{TOPIC_SLUGS[topic_id]}'
                for topic_id in TOPIC_IDS
            }
            firm_year_topic_proportions = firm_year_topic_proportions.rename(
                columns=renamed_topic_columns
            )
            final_topic_columns = list(renamed_topic_columns.values())

            expected = CFG['expected']
            assert len(sentence_topic_allocations) == expected['sentences_core']
            assert len(firm_year_topic_proportions) == expected['firm_years_core']
            assert firm_year_topic_proportions['RIC'].nunique() == expected['firms_core']
            assert firm_year_topic_proportions['doc_id'].is_unique
            assert firm_year_topic_proportions[final_topic_columns].ge(0).all().all()
            assert firm_year_topic_proportions[final_topic_columns].le(1).all().all()

            topic_prevalence = (
                firm_year_topic_proportions[final_topic_columns]
                .agg(['mean', 'std', 'median', 'min', 'max'])
                .T
                .reset_index()
                .rename(columns={'index': 'topic_variable'})
            )

            sentence_long = sentence_topic_allocations.melt(
                id_vars=['sentence_id', 'doc_id', 'RIC'],
                value_vars=topic_share_columns,
                var_name='topic_variable',
                value_name='sentence_weight',
            )
            sentence_long['Topic'] = (
                sentence_long['topic_variable']
                .str.extract(r'topic_(\d+)_share')[0]
                .astype(int)
            )
            sentence_long = sentence_long.loc[sentence_long['sentence_weight'] > 0].copy()

            core_segment_counts = (
                core_segments.groupby('topic_final_core')
                .size()
                .rename('core_segments_retained')
                .reset_index()
                .rename(columns={'topic_final_core': 'Topic'})
            )
            core_topic_profile = (
                sentence_long.groupby('Topic', as_index=False)
                .agg(
                    core_sentence_weight=('sentence_weight', 'sum'),
                    core_sentences_with_topic=('sentence_id', 'nunique'),
                    core_documents_with_topic=('doc_id', 'nunique'),
                    core_firms_with_topic=('RIC', 'nunique'),
                )
                .merge(core_segment_counts, on='Topic', how='left', validate='one_to_one')
            )
            firm_concentration = (
                sentence_long.groupby(['Topic', 'RIC'], as_index=False)['sentence_weight'].sum()
            )
            top_rows = (
                firm_concentration.sort_values(
                    ['Topic', 'sentence_weight'], ascending=[True, False]
                )
                .groupby('Topic', as_index=False)
                .first()
                .rename(columns={
                    'RIC': 'top_firm_core',
                    'sentence_weight': 'top_firm_sentence_weight',
                })
            )
            total_weights = (
                firm_concentration.groupby('Topic', as_index=False)['sentence_weight']
                .sum()
                .rename(columns={'sentence_weight': 'total_sentence_weight'})
            )
            top_rows = top_rows.merge(total_weights, on='Topic', validate='one_to_one')
            top_rows['top_firm_share_core'] = (
                top_rows['top_firm_sentence_weight'] / top_rows['total_sentence_weight']
            )
            core_topic_profile = core_topic_profile.merge(
                top_rows[['Topic', 'top_firm_core', 'top_firm_share_core']],
                on='Topic', how='left', validate='one_to_one'
            )

            provisional_columns = {
                'outliers_assigned', 'final_segments_provisional',
                'final_share_provisional', 'documents', 'firms',
                'top_firm', 'top_firm_share', 'top_3_firm_share'
            }
            topic_dictionary_core_only = topic_dictionary_base.drop(
                columns=[c for c in provisional_columns if c in topic_dictionary_base.columns]
            ).merge(
                core_topic_profile,
                on='Topic', how='left', validate='one_to_one'
            )

            sample_funnel = pd.DataFrame([
                {
                    'stage_order': 1,
                    'stage': 'Selected topic-model corpus before outlier exclusion',
                    'segments': expected['segments_input'],
                    'sentences': expected['sentences_input'],
                    'firm_years': expected['firm_years_input'],
                    'firms': expected['firms_input'],
                },
                {
                    'stage_order': 2,
                    'stage': 'Core-only corpus after excluding HDBSCAN label -1',
                    'segments': len(core_segments),
                    'sentences': len(sentence_topic_allocations),
                    'firm_years': len(firm_year_topic_proportions),
                    'firms': firm_year_topic_proportions['RIC'].nunique(),
                },
            ])

            quality_control = pd.DataFrame([
                {'check': 'outlier_segments_in_analytic_corpus', 'value': int(core_segments['topic_final_core'].eq(-1).sum())},
                {'check': 'cosine_reassignment_used', 'value': False},
                {'check': 'hdbscan_probabilities_used', 'value': False},
                {'check': 'duplicate_firm_years', 'value': int(firm_year_topic_proportions['doc_id'].duplicated().sum())},
                {'check': 'minimum_topic_share_sum', 'value': float(firm_year_topic_proportions[final_topic_columns].sum(axis=1).min())},
                {'check': 'maximum_topic_share_sum', 'value': float(firm_year_topic_proportions[final_topic_columns].sum(axis=1).max())},
                {'check': 'maximum_absolute_sum_deviation', 'value': float((firm_year_topic_proportions[final_topic_columns].sum(axis=1) - 1).abs().max())},
            ])

            print('Agregación core-only completada.')
            display(sample_funnel)
            print('Prevalencia empresa-año:')
            display(topic_prevalence)
            print('Perfil temático core-only:')
            display(topic_dictionary_core_only)
            print('Control de calidad:')
            display(quality_control)
            """
        ),
        markdown(
            """
            ## PAUSA OBLIGATORIA ANTES DE GUARDAR

            Verificar que:

            - el número de outliers excluidos coincide con el esperado;
            - no aparece ninguna fila `-1` en `core_segments`;
            - no se realizó reasignación por similitud coseno;
            - los documentos sin segmentos core quedaron fuera del panel;
            - todas las proporciones empresa-año suman uno;
            - la referencia continúa siendo el discurso ambiental general.

            Solo después de revisar estos resultados debe ejecutarse la siguiente celda.
            """
        ),
        markdown("## 5. Guardar salidas reproducibles"),
        code(
            r"""
            if DRY_RUN:
                print('DRY RUN: validación superada; no se guardaron archivos.')
            else:
                if FINAL_OUTPUT_DIR.exists():
                    raise FileExistsError(
                        f'La salida ya existe y no se sobrescribirá: {FINAL_OUTPUT_DIR}'
                    )
                temporary_output_dir = (
                    FINAL_OUTPUT_DIR.parent / f'{FINAL_OUTPUT_DIR.name}_INCOMPLETE'
                )
                if temporary_output_dir.exists():
                    raise FileExistsError(
                        f'Existe una salida incompleta: {temporary_output_dir}'
                    )
                temporary_output_dir.mkdir(parents=True, exist_ok=False)

                stem = CFG['channel_slug']
                k_tag = f"k{CFG['selected_k']:02d}"
                output_paths = {
                    'core_segments': temporary_output_dir / f'{stem}_segmentos_core_only_{k_tag}.parquet',
                    'sentence_allocations': temporary_output_dir / f'{stem}_oraciones_core_only_{k_tag}.parquet',
                    'firm_year_parquet': temporary_output_dir / f'{stem}_proporciones_topicos_empresa_anio_{k_tag}_core_only.parquet',
                    'firm_year_csv': temporary_output_dir / f'{stem}_proporciones_topicos_empresa_anio_{k_tag}_core_only.csv',
                    'topic_profile': temporary_output_dir / f'{stem}_perfil_topicos_{k_tag}_core_only.csv',
                    'topic_prevalence': temporary_output_dir / f'{stem}_prevalencia_topicos_empresa_anio_{k_tag}_core_only.csv',
                    'sample_funnel': temporary_output_dir / f'{stem}_embudo_muestral_{k_tag}_core_only.csv',
                    'excluded_documents': temporary_output_dir / f'{stem}_documentos_excluidos_sin_segmentos_core_{k_tag}.csv',
                    'quality_control': temporary_output_dir / f'{stem}_control_calidad_{k_tag}_core_only.csv',
                    'config': temporary_output_dir / f'{stem}_topicos_{k_tag}_core_only_config.json',
                }

                core_segments.to_parquet(output_paths['core_segments'], index=False)
                sentence_topic_allocations.to_parquet(
                    output_paths['sentence_allocations'], index=False
                )
                firm_year_topic_proportions.to_parquet(
                    output_paths['firm_year_parquet'], index=False
                )
                firm_year_topic_proportions.to_csv(
                    output_paths['firm_year_csv'], index=False, encoding='utf-8-sig'
                )
                topic_dictionary_core_only.to_csv(
                    output_paths['topic_profile'], index=False, encoding='utf-8-sig'
                )
                topic_prevalence.to_csv(
                    output_paths['topic_prevalence'], index=False, encoding='utf-8-sig'
                )
                sample_funnel.to_csv(
                    output_paths['sample_funnel'], index=False, encoding='utf-8-sig'
                )
                excluded_documents.to_csv(
                    output_paths['excluded_documents'], index=False, encoding='utf-8-sig'
                )
                quality_control.to_csv(
                    output_paths['quality_control'], index=False, encoding='utf-8-sig'
                )

                comparison_records = (
                    candidate_comparison
                    .sort_values('candidate_k_substantive')
                    .where(pd.notna(candidate_comparison), None)
                    .to_dict(orient='records')
                )
                for record in comparison_records:
                    for key, value in list(record.items()):
                        if isinstance(value, np.generic):
                            record[key] = value.item()

                final_config = {
                    'channel': CFG['channel'],
                    'analysis_version': 'core_only_no_outliers_v1',
                    'input_protocol': CFG['input_protocol'],
                    'selected_k': CFG['selected_k'],
                    'topic_solution_changed': False,
                    'selection_independent_of_regressions': True,
                    'candidate_comparison': comparison_records,
                    'reference_topic': REFERENCE_TOPIC,
                    'reference_topic_label_en': TOPIC_LABELS_EN[REFERENCE_TOPIC],
                    'reference_topic_label_es': TOPIC_LABELS_ES[REFERENCE_TOPIC],
                    'reference_rationale': 'shared generic environmental discourse baseline',
                    'topic_labels_en': {str(k): v for k, v in TOPIC_LABELS_EN.items()},
                    'topic_labels_es': {str(k): v for k, v in TOPIC_LABELS_ES.items()},
                    'topic_slugs': {str(k): v for k, v in TOPIC_SLUGS.items()},
                    'outlier_treatment': 'HDBSCAN label -1 excluded before sentence and firm-year aggregation',
                    'outlier_assignment_method': None,
                    'outliers_reassigned': 0,
                    'outlier_segments_excluded': int(CFG['expected']['outlier_segments']),
                    'cosine_similarity_used_for_assignment': False,
                    'hdbscan_probabilities_used': False,
                    'topic_measure': 'relative frequency of retained core environmental sentences',
                    'topic_denominator': 'non-outlier classified environmental sentences within firm-year',
                    'firm_years_excluded_all_noise': int(len(excluded_documents)),
                    'fragment_weighting': 'retained fragment shares averaged within original sentence; each retained sentence sums to one',
                    'aggregation_unit_for_regressions': 'firm-year',
                    'n_segments_input': int(len(assignments)),
                    'n_segments_core': int(len(core_segments)),
                    'n_sentences_core': int(len(sentence_topic_allocations)),
                    'n_firm_years_core': int(len(firm_year_topic_proportions)),
                    'n_firms_core': int(firm_year_topic_proportions['RIC'].nunique()),
                    'first_year': int(firm_year_topic_proportions['Year'].min()),
                    'last_year': int(firm_year_topic_proportions['Year'].max()),
                    'topic_proportions_sum_to_one': True,
                    'finbert_rerun': False,
                    'dictionary_modified': False,
                    'embeddings_recalculated': False,
                    'bertopic_retrained': False,
                    'input_paths': {key: str(path) for key, path in INPUT_PATHS.items()},
                    'input_sha256': {key: file_sha256(path) for key, path in INPUT_PATHS.items()},
                    'sample_funnel': sample_funnel.to_dict(orient='records'),
                    'versions': versions,
                }
                output_paths['config'].write_text(
                    json.dumps(final_config, indent=2, ensure_ascii=False),
                    encoding='utf-8',
                )

                manifest = {}
                for output_file in sorted(
                    path for path in temporary_output_dir.rglob('*') if path.is_file()
                ):
                    relative_name = output_file.relative_to(temporary_output_dir).as_posix()
                    manifest[relative_name] = file_sha256(output_file)
                manifest_path = (
                    temporary_output_dir
                    / f"{stem}_topicos_{k_tag}_core_only_manifest.json"
                )
                manifest_path.write_text(
                    json.dumps(manifest, indent=2, ensure_ascii=False),
                    encoding='utf-8',
                )
                temporary_output_dir.rename(FINAL_OUTPUT_DIR)

                print('Salida core-only guardada correctamente en:', FINAL_OUTPUT_DIR)
                print('Segmentos -1 excluidos:', CFG['expected']['outlier_segments'])
                print('Segmentos core retenidos:', len(core_segments))
                print('Documentos empresa-año:', len(firm_year_topic_proportions))
                print('Empresas:', firm_year_topic_proportions['RIC'].nunique())
                print('Las proporciones empresa-año suman uno.')
            """
        ),
        markdown(
            """
            ## Finalización

            Al terminar, comparte el mensaje final y las tablas de embudo, prevalencia y control de calidad.
            No continúes todavía con las regresiones hasta verificar conjuntamente los tres canales.
            """
        ),
    ]

    return {
        "cells": cells,
        "metadata": {
            "kernelspec": {
                "display_name": "Python (bertopic_env)",
                "language": "python",
                "name": "python3",
            },
            "language_info": {
                "name": "python",
                "version": "3.10",
                "mimetype": "text/x-python",
                "codemirror_mode": {"name": "ipython", "version": 3},
                "pygments_lexer": "ipython3",
                "nbconvert_exporter": "python",
                "file_extension": ".py",
            },
        },
        "nbformat": 4,
        "nbformat_minor": 5,
    }


def main():
    TARGET_ROOT.mkdir(parents=True, exist_ok=True)
    CODE_DIR.mkdir(parents=True, exist_ok=True)
    OUTPUT_ROOT.mkdir(parents=True, exist_ok=True)

    notebook_names = []
    for cfg in CONFIGS:
        filename = (
            f"{cfg['order']:02d}_{cfg['channel']}_"
            "Finalizacion_Core_Only_Sin_Outliers.ipynb"
        )
        notebook_path = CODE_DIR / filename
        notebook_path.write_text(
            json.dumps(notebook_for(cfg), indent=1, ensure_ascii=False),
            encoding="utf-8",
        )
        notebook_names.append(filename)

    generator_target = CODE_DIR / "00_generar_cuadernos_core_only.py"
    generator_target.write_text(
        Path(__file__).read_text(encoding="utf-8"),
        encoding="utf-8",
    )

    readme = f"""# Modificación de tópicos: exclusión de outliers HDBSCAN

## Decisión metodológica

- Los segmentos con `topic_before_outlier_assignment = -1` se eliminan.
- No se realiza reasignación mediante similitud coseno.
- No se utilizan probabilidades HDBSCAN.
- Se conservan las soluciones temáticas seleccionadas: CEO k=7, Facebook k=5 e Instagram k=5.
- Las proporciones se calculan sobre las oraciones ambientales core retenidas y suman uno por empresa-año.
- Las empresas-año sin ninguna oración core se excluyen del panel temático.

## Orden de ejecución

1. `{notebook_names[0]}`
2. `{notebook_names[1]}`
3. `{notebook_names[2]}`

Ejecutar cada cuaderno celda por celda. Detenerse en la pausa obligatoria antes de guardar y revisar los resultados.
No ejecutar todavía las regresiones hasta haber validado los tres canales.

## Salidas esperadas antes de integrar con información financiera

| Canal | Segmentos core | Empresa-año | Empresas |
|---|---:|---:|---:|
| CEO | 2.352 | 901 | 196 |
| Facebook | 2.291 | 455 | 76 |
| Instagram | 1.920 | 352 | 82 |

## Carpetas

- Código: `{CODE_DIR}`
- Salidas: `{OUTPUT_ROOT}`

Los archivos anteriores del proyecto no se modifican ni sobrescriben.
"""
    (TARGET_ROOT / "README.md").write_text(readme, encoding="utf-8")

    files_to_hash = [TARGET_ROOT / "README.md", generator_target] + [
        CODE_DIR / name for name in notebook_names
    ]
    notebook_manifest = {}
    for path in files_to_hash:
        digest = sha256(path.read_bytes()).hexdigest().upper()
        notebook_manifest[path.relative_to(TARGET_ROOT).as_posix()] = digest
    (TARGET_ROOT / "cuadernos_core_only_manifest.json").write_text(
        json.dumps(notebook_manifest, indent=2, ensure_ascii=False),
        encoding="utf-8",
    )

    print("Carpeta creada:", TARGET_ROOT)
    for name in notebook_names:
        print("Cuaderno:", CODE_DIR / name)
    print("Guía:", TARGET_ROOT / "README.md")
    print("Manifiesto:", TARGET_ROOT / "cuadernos_core_only_manifest.json")


if __name__ == "__main__":
    main()
