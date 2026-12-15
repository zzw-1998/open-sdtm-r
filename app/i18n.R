# Offline Simplified Chinese / English dictionary for OpenSDTM-R Studio.
# No remote language catalogs. CDISC submission values are not translated here.

.i18n_row <- function(key, zh, en) {
  list(key = key, zh = zh, en = en)
}

.i18n_rows <- list(
  .i18n_row("app.window_title", "OpenSDTM-R 工作室", "OpenSDTM-R Studio"),
  .i18n_row("app.footer", "OPEN-SDTM-001 为 100% 合成数据。不使用真实受试者、研究中心或申办方记录。", "OPEN-SDTM-001 is 100% synthetic. No real subjects, sites, or sponsor records are used."),
  .i18n_row("brand.subtitle", "合成 SDTM 工作室", "Synthetic SDTM Studio"),
  .i18n_row("lang.group", "语言", "Language"),
  .i18n_row("lang.zh", "中文", "中文"),
  .i18n_row("lang.en", "EN", "EN"),

  .i18n_row("nav.overview", "工作台总览", "Workbench Overview"),
  .i18n_row("nav.edc", "合成 EDC 实验室", "Synthetic EDC Lab"),
  .i18n_row("nav.spec", "虚拟规范浏览器", "Virtual Spec Explorer"),
  .i18n_row("nav.xpt", "SDTM 3.4 与 XPT", "SDTM 3.4 & XPT"),
  .i18n_row("nav.qc", "自动质控", "Automated QC"),
  .i18n_row("nav.audit", "命令行与去标识化审计", "CLI & De-ID Audit"),

  .i18n_row("tab.master", "主规范", "Master Spec"),
  .i18n_row("tab.datasets", "数据集汇总", "Dataset Summary"),
  .i18n_row("tab.codelist", "编码表", "Codelist"),
  .i18n_row("tab.tests", "发现类检查", "Finding Tests"),
  .i18n_row("tab.visits", "访视、规则与 SUPP", "Visits, Rules & SUPP"),
  .i18n_row("tab.data", "数据预览", "Data Preview"),
  .i18n_row("tab.vars", "变量元数据", "Variable Metadata"),
  .i18n_row("tab.parity", "双次运行一致性", "Double-Run Parity"),

  .i18n_row("eye.overview", "SDTMIG 3.4 / SDTM 2.0", "SDTMIG 3.4 / SDTM 2.0"),
  .i18n_row("p.overview", "研究 OPEN-SDTM-001。已保存场景在启动时加载。自定义运行只写入本次会话工作区。", "Study OPEN-SDTM-001. Saved scenarios load on startup. Custom runs stay in a session workspace."),
  .i18n_row("eye.edc", "合成原始 EDC", "Synthetic raw EDC"),
  .i18n_row("p.edc", "自定义生成只写入会话临时工作区，不会改写基线原始数据。", "Custom generation writes only under the session temporary workspace. Baseline raw data is left unchanged."),
  .i18n_row("eye.spec", "虚拟元数据", "Virtual metadata"),
  .i18n_row("p.spec", "五份工作簿是 SDTMIG 3.4 / SDTM 2.0 的结构依据。", "Five workbooks are the structural authority for SDTMIG 3.4 / SDTM 2.0."),
  .i18n_row("eye.xpt", "监管传输文件", "Regulatory transport"),
  .i18n_row("p.xpt", "每一份预览都由 haven 直接读取 SAS Transport v5 文件。变量名与官方英文标签保持 CDISC 原文。", "Each preview is read from the SAS Transport v5 file with haven. Variable names and official English labels stay in CDISC English."),
  .i18n_row("eye.qc", "统一发现项", "Unified findings"),
  .i18n_row("p.qc", "十四列登记表覆盖结构、主键、日期、术语、逻辑、EC/EX、SUPP 与跨域检查。", "Fourteen-column register across structure, keys, dates, terminology, logic, EC/EX, SUPP, and cross-domain checks."),
  .i18n_row("eye.audit", "可重复的发布检查", "Reproducible release checks"),
  .i18n_row("p.audit", "扫描项目中的禁止标记，并复制一条可重建同一场景类别的命令。", "Scan the project for prohibited tokens and copy a command that rebuilds the same scenario class."),

  .i18n_row("lbl.scenario", "场景", "Scenario"),
  .i18n_row("lbl.double_run", "核对 RUN1 与 RUN2 一致", "Verify RUN1 == RUN2"),
  .i18n_row("lbl.seed", "随机种子", "Random Seed"),
  .i18n_row("lbl.subjects", "受试者人数", "Subject Count"),
  .i18n_row("lbl.faults", "可注入故障类", "Injectable Fault Classes"),
  .i18n_row("lbl.raw_table", "原始表", "Raw table"),
  .i18n_row("lbl.domain", "域", "Domain"),
  .i18n_row("lbl.role", "角色", "Role"),
  .i18n_row("lbl.codelist", "编码表", "Codelist"),
  .i18n_row("lbl.dataset", "数据集", "Dataset"),
  .i18n_row("lbl.severity", "严重级别", "Severity"),
  .i18n_row("lbl.category", "检查类别", "Category"),
  .i18n_row("side.generator", "生成器", "Generator"),

  .i18n_row("btn.run_pipeline", "运行流水线与质控", "Run Pipeline & QC"),
  .i18n_row("btn.generate", "生成自定义 EDC 并运行完整流水线", "Generate Custom EDC & Run Full Pipeline"),
  .i18n_row("btn.faults_none", "清洁（无故障）", "Clean (None)"),
  .i18n_row("btn.faults_all", "压力（全部 12 类）", "Stress (All 12)"),
  .i18n_row("btn.audit", "运行实时去标识化与元数据审计", "Run Live De-ID Audit"),
  .i18n_row("btn.copy", "复制命令", "Copy command"),
  .i18n_row("btn.download_bundle", "下载交付物（.zip）", "Download Deliverables (.zip)"),
  .i18n_row("btn.download_raw", "下载当前原始表（.xlsx）", "Download current raw table (.xlsx)"),
  .i18n_row("btn.download_spec", "下载 Virtual_SDTM_Spec.xlsx", "Download Virtual_SDTM_Spec.xlsx"),
  .i18n_row("btn.download_meta_zip", "下载全部虚拟元数据（.zip）", "Download All Virtual Metadata (.zip)"),
  .i18n_row("btn.download_xpt", "下载 .xpt（SAS Transport v5）", "Download .xpt (SAS Transport v5)"),
  .i18n_row("btn.download_xlsx", "下载 .xlsx", "Download .xlsx"),
  .i18n_row("btn.download_csv", "下载 .csv", "Download .csv"),
  .i18n_row("btn.dl_overall", "总体质控汇总.xlsx", "Overall_QC_Summary.xlsx"),
  .i18n_row("btn.dl_domain", "分域质控明细.xlsx", "Domain_QC_Detail.xlsx"),
  .i18n_row("btn.dl_cross", "跨域质控.xlsx", "Cross_Domain_QC.xlsx"),
  .i18n_row("btn.dl_supp", "SUPP 验证报告.xlsx", "SUPP_Validation_Report.xlsx"),
  .i18n_row("btn.dl_json", "质控汇总.json", "qc_summary.json"),
  .i18n_row("btn.dl_html", "总体质控汇总.html", "Overall_QC_Summary.html"),
  .i18n_row("btn.download_bundle_full", "下载完整场景包（.zip）", "Download Complete Scenario Bundle (.zip)"),

  .i18n_row("card.domain_summary", "域汇总", "Domain Summary"),
  .i18n_row("card.highlights", "SDTMIG 3.4 / SDTM 2.0 要点", "SDTMIG 3.4 / SDTM 2.0 Highlights"),
  .i18n_row("card.deliverables", "交付物", "Deliverables"),
  .i18n_row("card.deliverables_help", "打包当前场景：SAS Transport v5 XPT、XLSX、CSV、质控报告和日志。", "Package the active scenario: SAS Transport v5 XPT, XLSX, CSV, QC reports, and logs."),
  .i18n_row("card.raw_explorer", "原始 EDC 表浏览器", "Raw EDC Table Explorer"),
  .i18n_row("card.fault_manifest", "故障清单", "Fault Manifest"),
  .i18n_row("card.visit_map", "访视与时期映射", "Visit Epoch Map"),
  .i18n_row("card.domain_rules", "域规则", "Domain Rules"),
  .i18n_row("card.supp_def", "SUPP 定义", "SUPP Definitions"),
  .i18n_row("card.scorecard", "故障注入检出记分卡", "Fault-Injection Detection Scorecard"),
  .i18n_row("card.findings", "发现项登记表", "Findings Register"),
  .i18n_row("card.findings_domain", "按域汇总的发现项", "Findings by Domain"),
  .i18n_row("card.findings_category", "按类别汇总的发现项", "Findings by Category"),
  .i18n_row("card.deid", "去标识化与元数据审计", "De-identification and metadata audit"),
  .i18n_row("card.cli", "可重复命令行", "Reproducible CLI"),
  .i18n_row("card.bundle", "完整场景包", "Complete scenario bundle"),
  .i18n_row("card.bundle_help", "当前场景的 XPT、XLSX、CSV、质控报告和日志。", "XPT, XLSX, CSV, QC reports, and logs for the active scenario."),

  .i18n_row("hl.armnrs", "未分配治疗组时，<code>DM.ARMNRS</code> 为 <code>SCREEN FAILURE</code>。", "<code>DM.ARMNRS</code> is <code>SCREEN FAILURE</code> when treatment arms are not assigned."),
  .i18n_row("hl.rfstdtc", "筛选失败受试者的 <code>DM.RFSTDTC</code> 留空。", "Screen failures leave <code>DM.RFSTDTC</code> blank."),
  .i18n_row("hl.lobxfl", "发现类使用 <code>--LOBXFL</code>（暴露前最后一次观察）。不再输出旧的 <code>--BLFL</code>。", "Findings use <code>--LOBXFL</code> (last observation before exposure). Legacy <code>--BLFL</code> is not emitted."),
  .i18n_row("hl.sv", "<code>SV</code> 包含 <code>SVPRESP</code>、<code>SVOCCUR</code>、<code>SVREASOC</code>、<code>SVCNTMOD</code> 和 <code>SVUPDES</code>。", "<code>SV</code> carries <code>SVPRESP</code>, <code>SVOCCUR</code>, <code>SVREASOC</code>, <code>SVCNTMOD</code>, and <code>SVUPDES</code>."),
  .i18n_row("hl.role", "SDTM 2.0 中 <code>--DOSFRQ</code> 与 <code>SVUPDES</code> 的 Role 为 Record Qualifier。", "SDTM 2.0 <code>--DOSFRQ</code> and <code>SVUPDES</code> use Role Record Qualifier."),
  .i18n_row("hl.ec", "<code>EC</code> 保留采集剂量。<code>ECOCCUR</code> 为 Y 的实际暴露进入 <code>EX</code>。", "<code>EC</code> keeps collected doses. <code>EX</code> keeps actual exposure where <code>ECOCCUR</code> is Y."),
  .i18n_row("hl.nd", "整页未做时生成一条 <code>EGALL</code> 或 <code>PEALL</code> 记录。", "Page-level not done is one <code>EGALL</code> or <code>PEALL</code> row."),
  .i18n_row("hl.clsig", "临床意义写入 <code>SUPPEG</code>、<code>SUPPLB</code> 和 <code>SUPPPE</code>。", "Clinical significance is routed to <code>SUPPEG</code>, <code>SUPPLB</code>, and <code>SUPPPE</code>."),
  .i18n_row("hl.ts", "<code>TS</code> 记录 <code>SDTMVER = 2.0</code> 与 <code>SDTIGVER = 3.4</code>。", "<code>TS</code> records <code>SDTMVER = 2.0</code> and <code>SDTIGVER = 3.4</code>."),

  .i18n_row("kpi.datasets.title", "SDTMIG 3.4 数据集", "SDTMIG 3.4 Datasets"),
  .i18n_row("kpi.datasets.caption", "5 个试验设计 / 15 个临床主域 / 9 个补充限定域", "5 TD / 15 Main / 9 SUPP"),
  .i18n_row("kpi.parity.title", "双次运行一致性", "Double-Run Parity"),
  .i18n_row("kpi.qc.title", "质控状态", "QC Status"),
  .i18n_row("kpi.fault.title", "故障检出覆盖率", "Fault Detection Coverage"),
  .i18n_row("kpi.qc.zero", "0 个错误 / 0 个警告", "0 Errors / 0 Warnings"),
  .i18n_row("kpi.qc.errors", "%d 个错误", "%d Errors"),
  .i18n_row("kpi.qc.both", "%d 个错误 / %d 个警告", "%d Errors / %d Warnings"),
  .i18n_row("kpi.fault.clean", "清洁基线", "Clean Baseline"),
  .i18n_row("kpi.fault.ratio", "%d / %d", "%d / %d"),
  .i18n_row("kpi.fault.pct", "%d / %d（%.0f%%）", "%d / %d (%.0f%%)"),
  .i18n_row("kpi.badge.pass", "通过", "PASS"),
  .i18n_row("kpi.badge.fail", "未通过", "FAIL"),
  .i18n_row("kpi.badge.review", "需复核", "REVIEW"),
  .i18n_row("kpi.parity.caption", "29 个数据集逐值比对", "Value compare across 29 datasets"),

  .i18n_row("scenario.demo_clean", "demo_clean - 清洁基线（0 个错误）", "demo_clean - Clean Baseline (0 Errors)"),
  .i18n_row("scenario.demo_qc_stress", "demo_qc_stress - 12 类故障压力基准", "demo_qc_stress - 12-Fault Stress Benchmark"),
  .i18n_row("scenario.custom_run", "custom_run - 会话工作区", "custom_run - Session Workspace"),

  .i18n_row("grp.td", "试验设计域 (5)", "Trial Design (5)"),
  .i18n_row("grp.main", "临床主域 (15)", "Clinical Main (15)"),
  .i18n_row("grp.supp", "补充限定域 (9)", "Supplemental Qualifiers (9)"),
  .i18n_row("opt.all", "全部", "All"),

  .i18n_row("sev.ERROR", "错误", "ERROR"),
  .i18n_row("sev.WARNING", "警告", "WARNING"),
  .i18n_row("status.OPEN", "未关闭", "OPEN"),
  .i18n_row("status.ACTIVE", "有效", "ACTIVE"),
  .i18n_row("result.PASS", "通过", "PASS"),
  .i18n_row("result.FAIL", "未通过", "FAIL"),
  .i18n_row("result.MISSING", "缺失", "MISSING"),
  .i18n_row("flag.TRUE", "是", "TRUE"),
  .i18n_row("flag.FALSE", "否", "FALSE"),
  .i18n_row("flag.Y", "是", "Y"),
  .i18n_row("flag.N", "否", "N"),
  .i18n_row("flag.PASS", "通过", "PASS"),
  .i18n_row("flag.FAIL", "未通过", "FAIL"),

  .i18n_row("cat.STRUCTURE", "结构", "STRUCTURE"),
  .i18n_row("cat.KEY", "主键", "KEY"),
  .i18n_row("cat.PLACEHOLDER", "占位符", "PLACEHOLDER"),
  .i18n_row("cat.DATETIME", "日期时间", "DATETIME"),
  .i18n_row("cat.CONTROLLED_TERMINOLOGY", "受控术语", "CONTROLLED_TERMINOLOGY"),
  .i18n_row("cat.LOGIC", "逻辑", "LOGIC"),
  .i18n_row("cat.EC_EX", "暴露采集/暴露", "EC_EX"),
  .i18n_row("cat.SUPP", "补充限定", "SUPP"),
  .i18n_row("cat.CROSS_DOMAIN", "跨域", "CROSS_DOMAIN"),

  .i18n_row("role.Identifier", "标识符", "Identifier"),
  .i18n_row("role.Topic", "主题", "Topic"),
  .i18n_row("role.Record Qualifier", "记录限定语", "Record Qualifier"),
  .i18n_row("role.Synonym Qualifier", "同义限定语", "Synonym Qualifier"),
  .i18n_row("role.Grouping Qualifier", "分组限定语", "Grouping Qualifier"),
  .i18n_row("role.Variable Qualifier", "变量限定语", "Variable Qualifier"),
  .i18n_row("role.Result Qualifier", "结果限定语", "Result Qualifier"),
  .i18n_row("role.Timing", "时间", "Timing"),
  .i18n_row("role.Rule", "规则", "Rule"),

  .i18n_row("raw.DM_raw", "人口学", "Demographics"),
  .i18n_row("raw.SV_raw", "受试者访视", "Subject Visits"),
  .i18n_row("raw.SE_raw", "受试者元素", "Subject Elements"),
  .i18n_row("raw.DS_raw", "处置", "Disposition"),
  .i18n_row("raw.IE_raw", "入选/排除标准", "Inclusion/Exclusion"),
  .i18n_row("raw.EC_raw", "采集暴露", "Exposure as Collected"),
  .i18n_row("raw.AE_raw", "不良事件", "Adverse Events"),
  .i18n_row("raw.CM_raw", "合并用药", "Concomitant Medications"),
  .i18n_row("raw.MH_raw", "既往病史", "Medical History"),
  .i18n_row("raw.SU_raw", "物质使用", "Substance Use"),
  .i18n_row("raw.VS_raw", "生命体征", "Vital Signs"),
  .i18n_row("raw.EG_raw", "心电图", "ECG"),
  .i18n_row("raw.LB_raw", "实验室检查", "Laboratory"),
  .i18n_row("raw.PE_raw", "体格检查", "Physical Examination"),

  .i18n_row("fault.DTC-TIMEONLY-001.title", "仅有时间、缺少日历日期", "Time without a date"),
  .i18n_row("fault.DTC-TIMEONLY-001.desc", "LB 与 SV 填写了时间，但日历日期为空。不得以仅时间形式写入 SDTM。", "Time is populated and the calendar date is blank in LB_raw and SV_raw."),
  .i18n_row("fault.DTC-ORDER-001.title", "结束日期早于开始日期", "End date before start date"),
  .i18n_row("fault.DTC-ORDER-001.desc", "AE 与 CM 的结束日期早于开始日期。", "End date is earlier than start date in AE_raw and CM_raw."),
  .i18n_row("fault.LOGIC-FORM-ROUTE-001.title", "片剂与静脉途径组合", "Tablet with intravenous route"),
  .i18n_row("fault.LOGIC-FORM-ROUTE-001.desc", "EC 将剂型 TABLET（片剂）与途径 INTRAVENOUS（静脉）配对。", "EC_raw pairs dose form TABLET with route INTRAVENOUS."),
  .i18n_row("fault.XDOM-SF-EX-001.title", "筛选失败受试者接受研究治疗", "Screen failure receives study treatment"),
  .i18n_row("fault.XDOM-SF-EX-001.desc", "筛选失败受试者在 EC 中存在 ECOCCUR 为是的研究治疗记录。", "A screen-failure subject has an EC_raw row with ECOCCUR 1 (Yes)."),
  .i18n_row("fault.LOGIC-NORMAL-SIG-001.title", "正常检查被标为有临床意义", "Normal exam flagged clinically significant"),
  .i18n_row("fault.LOGIC-NORMAL-SIG-001.desc", "PE 判读为 NORMAL，同时临床意义为是，并映射到 SUPPPE 的 Y。", "PE_raw has interpretation NORMAL and PECLSIG 1, which maps to Y in SUPPPE."),
  .i18n_row("fault.CT-UNMAPPED-001.title", "受控术语代码无法映射", "Unmapped controlled-terminology code"),
  .i18n_row("fault.CT-UNMAPPED-001.desc", "AE 严重程度使用未映射代码 99，EC 剂量调整使用未映射代码 88。", "AE_raw severity uses unmapped code 99 and EC_raw dose adjustment uses unmapped code 88."),
  .i18n_row("fault.PLC-ORDINAL-001.title", "文本字段残留序号占位值", "Ordinal placeholder in a text field"),
  .i18n_row("fault.PLC-ORDINAL-001.desc", "原文或原因字段含序号占位值 19 或 53。", "Character verbatim or reason fields contain ordinal placeholders 19 and 53."),
  .i18n_row("fault.LOGIC-ND-RESULT-001.title", "未做与结果值同时存在", "Not done with a populated result"),
  .i18n_row("fault.LOGIC-ND-RESULT-001.desc", "LB 与 EG 标记为 NOT DONE，同时仍填写了测量结果。", "LB_raw and EG_raw mark NOT DONE while a measurement result is also populated."),
  .i18n_row("fault.LOGIC-DOSE-001.title", "数值剂量与剂量文本同时存在", "Numeric dose and dose text together"),
  .i18n_row("fault.LOGIC-DOSE-001.desc", "CM 同一行同时填写数值剂量与自由文本剂量。", "CM_raw populates numeric CMDOSE and free-text CMDOSTXT on the same row."),
  .i18n_row("fault.TIME-ONGO-END-001.title", "持续进行与结束日期同时存在", "Ongoing flag with an end date"),
  .i18n_row("fault.TIME-ONGO-END-001.desc", "CM 与 AE 标记为持续进行，同时又有结束日期。", "CM_raw and AE_raw are marked ongoing (1) and also have an end date."),
  .i18n_row("fault.SUPP-ORPHAN-001.title", "孤立的补充限定记录", "Orphan supplemental qualifier"),
  .i18n_row("fault.SUPP-ORPHAN-001.desc", "SUPPAE 存在无法关联到父域序列的补充记录（IDVARVAL 9999）。", "SUPPAE_orphan_stress.csv contains an unlinked supplemental row with IDVARVAL 9999."),
  .i18n_row("fault.XDOM-SV-AE-001.title", "不良事件早于知情同意", "Adverse event before informed consent"),
  .i18n_row("fault.XDOM-SV-AE-001.desc", "AE 发生日期早于受试者知情同意日期 RFICDTC。", "AE_raw onset is earlier than the subject informed consent date RFICDTC."),

  .i18n_row("badge.detected", "已检出", "DETECTED"),
  .i18n_row("badge.miss", "未检出", "NOT DETECTED"),

  .i18n_row("empty.no_faults.title", "未注入故障", "No faults injected"),
  .i18n_row("empty.no_faults.body", "当前场景的故障清单为空。", "The active scenario has an empty fault manifest."),
  .i18n_row("empty.parity_missing.title", "尚无双次运行比对", "Double-run comparison is not available"),
  .i18n_row("empty.parity_missing.body", "打开“核对 RUN1 与 RUN2 一致”并运行流水线后，才会记录 RUN1 与 RUN2。", "Turn on Verify RUN1 == RUN2 and run the pipeline to record RUN1 against RUN2."),
  .i18n_row("empty.parity_row.title", "所选数据集不在比对文件中", "Selected dataset is not in the comparison file."),
  .i18n_row("empty.parity_row.body", "下方显示完整比对表。", "The full comparison is shown below."),
  .i18n_row("empty.qc_pass.title", "全部 SDTMIG 3.4 质控检查已通过 — 0 个错误 / 0 个警告", "All SDTMIG 3.4 QC Checks Passed — 0 Errors / 0 Warnings"),
  .i18n_row("empty.qc_pass.body", "当前场景至少有一条发现项时，才会显示按域和按类别的图。", "Domain and category charts appear when the active scenario has at least one finding."),
  .i18n_row("empty.qc_pass_rows.title", "全部 SDTMIG 3.4 质控检查已通过 — %d 个错误 / %d 个警告", "All SDTMIG 3.4 QC Checks Passed — %d Errors / %d Warnings"),
  .i18n_row("empty.qc_pass_rows.body", "发现项登记表有记录，但没有错误或警告。", "The findings register has rows, and none are errors or warnings."),
  .i18n_row("empty.score_clean.title", "清洁基线", "Clean Baseline"),
  .i18n_row("empty.score_clean.body", "本场景未对故障注入类记分。请打开 demo_qc_stress 查看 12 类基准。", "No fault-injection classes were scored for this scenario. Open demo_qc_stress for the 12-class benchmark."),
  .i18n_row("empty.audit_idle.title", "本次会话尚未运行审计", "Audit has not been run in this session"),
  .i18n_row("empty.audit_idle.body", "该按钮扫描项目文本和工作簿核心属性，不会修改已保存的基线。", "The button scans project text and workbook core properties. Saved baselines are not modified."),

  .i18n_row("audit.heading", "去标识化审计：%s", "De-identification audit: %s"),
  .i18n_row("audit.status", "状态", "Status"),
  .i18n_row("audit.files", "文本文件", "Text files"),
  .i18n_row("audit.xlsx", "Excel 工作簿", "Excel workbooks"),
  .i18n_row("audit.findings", "发现项", "Findings"),
  .i18n_row("audit.seconds", "耗时（秒）", "Elapsed seconds"),
  .i18n_row("audit.PASS", "通过", "PASS"),
  .i18n_row("audit.FAIL", "未通过", "FAIL"),

  .i18n_row("xpt.no_label", "传输文件未存储数据集标签", "Dataset label not stored on the transport file"),
  .i18n_row("xpt.shape", "%d 行 × %d 列", "%d rows x %d columns"),
  .i18n_row("xpt.label_note", "下表同时给出官方 XPT 英文变量标签与中文标签。英文标签仍是提交用原文。", "Both the official XPT English variable label and the Chinese label are shown. The English label remains the submission text."),
  .i18n_row("findings.count", "显示 %d / %d 条发现项。", "Showing %d of %d findings."),
  .i18n_row("parity.line", " RUN1 %s 行 / %s 列，RUN2 %s 行 / %s 列。标签 %s，数值 %s，XPT 往返 %s。", " RUN1 %s rows / %s cols, RUN2 %s rows / %s cols. Labels %s, values %s, XPT round-trip %s."),

  .i18n_row("prog.pipeline", "运行流水线与质控", "Run Pipeline & QC"),
  .i18n_row("prog.convert", "正在转换 SDTM 域", "Converting SDTM domains"),
  .i18n_row("prog.qc", "正在执行质控检查", "Running QC checks"),
  .i18n_row("prog.reports", "正在写出质控报告", "Writing QC reports"),
  .i18n_row("prog.complete", "完成", "Complete"),
  .i18n_row("prog.custom", "自定义 EDC 与流水线", "Custom EDC and pipeline"),
  .i18n_row("prog.generating", "正在生成合成 EDC", "Generating synthetic EDC"),
  .i18n_row("prog.audit", "去标识化审计", "De-identification audit"),
  .i18n_row("prog.scanning", "正在扫描文本与工作簿", "Scanning text and workbooks"),

  .i18n_row("toast.pipeline", "%s 已完成。质控 %s。", "%s finished. QC %s."),
  .i18n_row("toast.custom", "custom_run 已就绪。受试者 %d 人，故障 %d 类，质控 %s。", "custom_run is ready. Subjects %d, faults %d, QC %s."),
  .i18n_row("toast.bad_n", "受试者人数必须是 6 到 48 的整数。", "Subject count must be an integer from 6 to 48."),
  .i18n_row("toast.bad_seed", "随机种子必须是整数。", "Random seed must be an integer."),

  .i18n_row("cli.partial", "工作室可选择部分故障类。命令行压力场景会注入全部 %d 类。", "A partial fault set is available in the Studio. The CLI stress scenario injects all %d classes."),

  .i18n_row("val.scenario", "该场景尚未加载。", "This scenario is not loaded yet."),
  .i18n_row("val.summary", "质控汇总不可用。", "QC summary is not available."),
  .i18n_row("val.domain", "域汇总不可用。", "Domain summary is not available."),
  .i18n_row("val.raw", "该原始表尚未生成。", "This raw table has not been generated."),
  .i18n_row("val.xpt", "本场景中没有 SAS Transport v5 文件。", "The SAS Transport v5 file is not in this scenario."),
  .i18n_row("val.domain_chart", "没有可绘图的域计数。", "No domain counts to chart."),
  .i18n_row("val.category_chart", "没有可绘图的类别计数。", "No category counts to chart."),
  .i18n_row("val.parity_empty", "double_run_compare.csv 没有记录。", "double_run_compare.csv has no rows."),
  .i18n_row("dt.empty", "没有可显示的行。", "No rows to display."),

  .i18n_row("chart.findings", "发现项", "Findings"),
  .i18n_row("chart.legend", "严重级别", "Severity"),

  .i18n_row("col.Check_ID", "检查编号", "Check_ID"),
  .i18n_row("col.Domain", "域", "Domain"),
  .i18n_row("col.Severity", "严重级别", "Severity"),
  .i18n_row("col.Category", "检查类别", "Category"),
  .i18n_row("col.USUBJID", "受试者", "USUBJID"),
  .i18n_row("col.Record_Key", "记录键", "Record_Key"),
  .i18n_row("col.Variable", "变量", "Variable"),
  .i18n_row("col.Source_Value", "源值", "Source_Value"),
  .i18n_row("col.Target_Value", "目标值", "Target_Value"),
  .i18n_row("col.Expected_Rule", "期望规则", "Expected_Rule"),
  .i18n_row("col.Message", "信息", "Message"),
  .i18n_row("col.Suggested_Action", "建议措施", "Suggested_Action"),
  .i18n_row("col.Program_Module", "程序模块", "Program_Module"),
  .i18n_row("col.Status", "状态", "Status"),
  .i18n_row("col.Rows", "行数", "Rows"),
  .i18n_row("col.Errors", "错误数", "Errors"),
  .i18n_row("col.Warnings", "警告数", "Warnings"),
  .i18n_row("col.Findings", "发现项数", "Findings"),
  .i18n_row("col.Fault_ID", "故障编号", "Fault_ID"),
  .i18n_row("col.Expected_Check_ID", "期望检查编号", "Expected_Check_ID"),
  .i18n_row("col.Injected_Rows", "注入行数", "Injected_Rows"),
  .i18n_row("col.Matched_Rows", "匹配行数", "Matched_Rows"),
  .i18n_row("col.Finding_Count", "发现项数", "Finding_Count"),
  .i18n_row("col.Detected", "检出", "Detected"),
  .i18n_row("col.Coverage_Pct", "覆盖率（%）", "Coverage_Pct"),
  .i18n_row("col.Dataset", "数据集", "Dataset"),
  .i18n_row("col.Run1_Rows", "RUN1 行数", "Run1_Rows"),
  .i18n_row("col.Run2_Rows", "RUN2 行数", "Run2_Rows"),
  .i18n_row("col.Run1_Cols", "RUN1 列数", "Run1_Cols"),
  .i18n_row("col.Run2_Cols", "RUN2 列数", "Run2_Cols"),
  .i18n_row("col.Labels_Match", "标签一致", "Labels_Match"),
  .i18n_row("col.Values_Match", "数值一致", "Values_Match"),
  .i18n_row("col.XPT_Roundtrip_OK", "XPT 往返一致", "XPT_Roundtrip_OK"),
  .i18n_row("col.Result", "结果", "Result"),
  .i18n_row("col.Order", "顺序", "Order"),
  .i18n_row("col.Label", "英文标签（XPT）", "Label"),
  .i18n_row("col.Chinese_Label", "中文标签", "Chinese_Label"),
  .i18n_row("col.Type", "类型", "Type"),
  .i18n_row("col.Length", "长度", "Length"),
  .i18n_row("col.Label_Chars", "标签字符数", "Label_Chars"),
  .i18n_row("col.SUBJID", "受试者编号", "SUBJID"),
  .i18n_row("col.Record_Ref", "记录引用", "Record_Ref"),
  .i18n_row("col.Injected_Value", "注入值", "Injected_Value"),
  .i18n_row("col.Description", "说明", "Description"),
  .i18n_row("col.File", "文件", "File"),
  .i18n_row("col.Line", "行号", "Line"),
  .i18n_row("col.Rule", "规则", "Rule"),
  .i18n_row("col.Excerpt", "摘录", "Excerpt"),
  .i18n_row("col.Dataset_Label", "数据集标签", "Dataset_Label"),
  .i18n_row("col.Variable_Label", "变量标签", "Variable_Label"),
  .i18n_row("col.Role", "角色", "Role"),
  .i18n_row("col.Core", "核心", "Core"),
  .i18n_row("col.Origin", "来源", "Origin"),
  .i18n_row("col.Source_Dataset", "源数据集", "Source_Dataset"),
  .i18n_row("col.Source_Variable", "源变量", "Source_Variable"),
  .i18n_row("col.Mapping_Rule", "映射规则", "Mapping_Rule"),
  .i18n_row("col.Codelist", "编码表", "Codelist"),
  .i18n_row("col.Derivation_Rule", "衍生规则", "Derivation_Rule"),
  .i18n_row("col.Key_Flag", "关键变量", "Key_Flag"),
  .i18n_row("col.Sort_Order", "排序", "Sort_Order"),
  .i18n_row("col.Standard_Version", "标准版本", "Standard_Version"),
  .i18n_row("col.Comment", "备注", "Comment"),
  .i18n_row("col.Class", "类别", "Class"),
  .i18n_row("col.Variable_Count", "变量数", "Variable_Count"),
  .i18n_row("col.Key_Variables", "关键变量", "Key_Variables"),
  .i18n_row("col.Source_Code", "源代码", "Source_Code"),
  .i18n_row("col.Source_Label_CN", "源中文标签", "Source_Label_CN"),
  .i18n_row("col.Submission_Value", "提交值", "Submission_Value"),
  .i18n_row("col.CDISC_CT_Code", "CDISC CT 代码", "CDISC_CT_Code"),
  .i18n_row("col.CT_Version", "CT 版本", "CT_Version"),
  .i18n_row("col.TESTCD", "测试代码", "TESTCD"),
  .i18n_row("col.TEST", "测试名称", "TEST"),
  .i18n_row("col.CAT", "分类", "CAT"),
  .i18n_row("col.Standard_Unit", "标准单位", "Standard_Unit"),
  .i18n_row("col.Result_Type", "结果类型", "Result_Type"),
  .i18n_row("col.Ref_Low", "参考下限", "Ref_Low"),
  .i18n_row("col.Ref_High", "参考上限", "Ref_High"),
  .i18n_row("col.VISITNUM", "访视编号", "VISITNUM"),
  .i18n_row("col.VISIT", "访视", "VISIT"),
  .i18n_row("col.VISIT_CN", "访视（中文）", "VISIT_CN"),
  .i18n_row("col.VISITDY", "计划研究日", "VISITDY"),
  .i18n_row("col.EPOCH", "时期", "EPOCH"),
  .i18n_row("col.Window_Low", "窗口下限", "Window_Low"),
  .i18n_row("col.Window_High", "窗口上限", "Window_High"),
  .i18n_row("col.Rule_ID", "规则编号", "Rule_ID"),
  .i18n_row("col.Rule_Type", "规则类型", "Rule_Type"),
  .i18n_row("col.Target_Variable", "目标变量", "Target_Variable"),
  .i18n_row("col.Rule_Description", "规则说明", "Rule_Description"),
  .i18n_row("col.RDOMAIN", "父域", "RDOMAIN"),
  .i18n_row("col.QNAM", "限定名", "QNAM"),
  .i18n_row("col.QLABEL", "限定标签", "QLABEL"),
  .i18n_row("col.QORIG", "限定来源", "QORIG"),
  .i18n_row("col.QEVAL", "评估者", "QEVAL")
)

.i18n_keys <- vapply(.i18n_rows, `[[`, character(1), "key")
if (anyDuplicated(.i18n_keys)) {
  stop("Duplicate i18n key: ", paste(unique(.i18n_keys[duplicated(.i18n_keys)]), collapse = ", "))
}

I18N <- list(
  zh = stats::setNames(lapply(.i18n_rows, `[[`, "zh"), .i18n_keys),
  en = stats::setNames(lapply(.i18n_rows, `[[`, "en"), .i18n_keys)
)
rm(.i18n_rows, .i18n_keys, .i18n_row)

tr <- function(key, lang = "zh", ...) {
  if (length(key) != 1L || is.na(key) || !nzchar(key)) {
    return("")
  }
  if (length(lang) != 1L || is.na(lang) || !lang %in% c("zh", "en")) {
    lang <- "zh"
  }
  text <- I18N[[lang]][[key]]
  if (is.null(text)) {
    text <- I18N[["en"]][[key]]
  }
  if (is.null(text)) {
    text <- key
  }
  text <- as.character(text)[[1L]]
  if (!...length()) {
    return(text)
  }
  dots <- list(...)
  tryCatch(
    do.call(sprintf, c(list(text), dots)),
    error = function(e) text
  )
}

t_ui <- function(key, default_lang = "zh") {
  htmltools::tags$span(
    class = "i18n-text",
    "data-i18n" = key,
    tr(key, default_lang)
  )
}

t_ui_html <- function(key, default_lang = "zh") {
  htmltools::tags$span(
    class = "i18n-text",
    "data-i18n" = key,
    "data-i18n-html" = "1",
    htmltools::HTML(tr(key, default_lang))
  )
}

get_i18n_dict <- function(lang = "zh") {
  if (length(lang) != 1L || is.na(lang) || !lang %in% c("zh", "en")) {
    lang <- "zh"
  }
  I18N[[lang]]
}

dt_language_options <- function(lang = "zh") {
  if (length(lang) != 1L || is.na(lang) || !identical(lang, "en")) {
    return(list(
      sProcessing = "处理中...",
      sLengthMenu = "显示 _MENU_ 条",
      sZeroRecords = "没有匹配的记录",
      sInfo = "显示第 _START_ 至 _END_ 条，共 _TOTAL_ 条",
      sInfoEmpty = "显示第 0 至 0 条，共 0 条",
      sInfoFiltered = "（从 _MAX_ 条中筛选）",
      sSearch = "搜索：",
      sEmptyTable = "没有可显示的行。",
      oPaginate = list(
        sFirst = "首页",
        sPrevious = "上一页",
        sNext = "下一页",
        sLast = "末页"
      )
    ))
  }
  list(
    sProcessing = "Processing...",
    sLengthMenu = "Show _MENU_ entries",
    sZeroRecords = "No matching records found",
    sInfo = "Showing _START_ to _END_ of _TOTAL_ entries",
    sInfoEmpty = "Showing 0 to 0 of 0 entries",
    sInfoFiltered = "(filtered from _MAX_ total entries)",
    sSearch = "Search:",
    sEmptyTable = "No rows to display.",
    oPaginate = list(
      sFirst = "First",
      sPrevious = "Previous",
      sNext = "Next",
      sLast = "Last"
    )
  )
}
