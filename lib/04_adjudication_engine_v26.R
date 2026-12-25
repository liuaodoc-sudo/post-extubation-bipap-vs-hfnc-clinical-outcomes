# 04_adjudication_engine_v26.R — Standalone Algorithm-Blinded Adjudication Engine & Multi-Field Guard (C1 & C2)
# Source in a secure PhysioNet-authorized environment. In memory only. Never send a key to a reviewer.
# Running this file alone executes synthetic unit tests for judge(), timeline(), review_guard(), and field_summary().
# Upgraded in v2.6 (M-B / F8): integrates full multi-field reader validation & per-field arbitration guard
# (hfnc_device_flow, conflict, airway_type='none', late_to_index_discharge='not_applicable', C2 episode_link='Y' rule).
suppressPackageStartupMessages(library(data.table))
blank_cases <- function(id, task = c("C1", "C2")) {
  task <- match.arg(task); stopifnot(!anyDuplicated(id), !anyNA(id))
  a <- data.table(case_id = id, decision = NA_character_, evidence = NA_character_)
  if (task == "C1") {
    a[, c("airway_second", "late_to_index_discharge", "eligible_at_T",
          "airway_type", "exposure_support_verified") :=
        list(NA_real_, NA_character_, NA_character_, NA_character_, NA_character_)]
  }
  if (task == "C2") {
    a[, c("episode_link", "reason") := list(NA_character_, NA_character_)]
  }
  list(reader1 = copy(a), reader2 = copy(a))
}
# Supply structured, de-identified events without note text. Keep the complete record as a long table.
# Provide one metadata row per reviewed admission, start at E. Include explicit end of ascertainment.
timeline <- function(ev,meta){
 stopifnot(all(c("case_id","t","kind","value")%in%names(ev)),all(c("case_id","E","T","exit")%in%names(meta)))
 stopifnot(!anyDuplicated(meta$case_id),!anyNA(meta[,.(case_id,E,T,exit)]),all(meta$E<=meta$T),all(meta$T<=meta$exit))
 stopifnot(all(ev$case_id%in%meta$case_id),!anyNA(ev$t))
 u <- merge(ev[,.(case_id,t,kind,value)],meta[,.(case_id,E,T,exit)],by="case_id")
 u <- u[t>=E & t<=exit]
 u[,relative_sec:=as.numeric(difftime(t,T,units="secs"))]
 u[,window:=fcase(relative_sec<=0,"E_to_T",relative_sec<=72*3600,"postT_through_72h",default="after72h_to_exit")]
 u[,value:=gsub("[\r\n]"," ",as.character(value))]
 list(events=u[order(case_id,relative_sec),.(case_id,relative_sec,window,kind,value)],
   coverage=meta[,.(case_id,from_sec=as.numeric(difftime(E,T,units="secs")),to_sec=as.numeric(difftime(exit,T,units="secs")),has_any=case_id%in%u$case_id)])
}
# C1 decision = Y/N/U for incident airway in (T,T+72h] within index admission.
# C2 decision = acute/routine/mixed/U. U includes missing/ambiguous episode linkage.
# Third reviewer decisions for every conflict. No overwriting independent ratings.
judge <- function(key,r1,r2,third=NULL,task=c("C1","C2"),population=NULL){
 task <- match.arg(task); k <- copy(as.data.table(key))
 if(task=="C1" && "c1_stratum"%in%names(k))setnames(k,"c1_stratum","stratum")
 allowed <- if(task=="C1")c("Y","N","U") else c("acute","routine","mixed","U")
 stopifnot(all(c("case_id","arm_detail","stratum","stratum_N","stratum_n")%in%names(k)),
  !anyDuplicated(k$case_id), !anyNA(k$case_id), !anyNA(k$arm_detail),!anyNA(k$stratum),
  all(k$stratum_N>=k$stratum_n), all(k$stratum_n>0))
 valid <- k[,.(ok=uniqueN(stratum_N)==1L & all(stratum_n==.N)),by=stratum]
 stopifnot(all(valid$ok))
 read_answer <- function(y,ref){
   y <- as.data.table(y)
   stopifnot(all(c("case_id","decision")%in%names(y)),!anyDuplicated(y$case_id),
    setequal(y$case_id,ref),all(y$decision%in%allowed))
   y$decision[match(ref,y$case_id)]
 }
 k[,a1:=read_answer(r1,case_id)]; k[,a2:=read_answer(r2,case_id)]
 k[,adjudicated:=a1];bad <- which(k$a1!=k$a2)
 if(length(bad)){
   if(is.null(third))stop("Obtain arbitration for every disagreement.")
   k[bad,adjudicated:=read_answer(third,case_id)]
 }
 k[,ipw:=stratum_N/stratum_n]
 if(!is.null(population)){
   # population = one row per full target admission. Key joined only after adjudication.
   p <- as.data.table(population)
   stopifnot(!anyDuplicated(p$hadm_id),!anyDuplicated(k$hadm_id),all(k$hadm_id%in%p$hadm_id),
     all(k$arm_detail==p$arm_detail[match(k$hadm_id,p$hadm_id)]),nrow(p)==sum(k$ipw) || abs(nrow(p)-sum(k$ipw))<1e-6)
   k[,ow:=p$ow_v2[match(hadm_id,p$hadm_id)]]
   stopifnot(all(is.finite(k$ow)&k$ow>0))
 }
 agree <- k[,.(n=.N,raw=mean(a1==a2),weighted=weighted.mean(a1==a2,ipw),arbitrated=sum(a1!=a2)),by=arm_detail]
 summarize <- function(x,nm){
   x <- copy(x);x[,w:=if(nm=="sample_ipw")ipw else ipw*ow]
   tab <- x[,.(n=.N,weight=sum(w)),by=.(arm_detail,adjudicated)]
   tab[,share:=weight/sum(weight),by=arm_detail]
   if(task=="C2")return(list(intent=tab))
   stopifnot(all(x$death_72h%in%0:1))
   diag <- rbindlist(lapply(c("algo_reint_72h_naive","algo_reint_72h_acimv"),function(rule){
     stopifnot(all(x[[rule]]%in%0:1))
     x[,pos:=get(rule)==1]
     x[,{
       ok <- adjudicated!="U"; yes <- adjudicated=="Y"; no <- adjudicated=="N"
       ratio <- function(z,u)if(sum(w[u])>0)sum(w[z&u])/sum(w[u]) else NA_real_
       .(rule=rule,unknown=weighted.mean(!ok,w),disagreement_known=ratio(pos!=yes,ok),
         PPV_known=ratio(yes,ok&pos),NPV_known=ratio(no,ok&!pos),
         false_positive_known=ratio(pos,no),false_negative_known=ratio(!pos,yes))
     },by=arm_detail]
   }))
   # Hájek scenarios, changing only U. Death remains failure even with an indeterminate airway.
   risks <- x[,.(lo=weighted.mean(adjudicated=="Y"|death_72h==1,w),
                 hi=weighted.mean(adjudicated!="N"|death_72h==1,w)),by=arm_detail]
   stopifnot(setequal(risks$arm_detail,c("BiPAP","HFNC")))
   rd <- c(low=100*(risks[arm_detail=="BiPAP",lo]-risks[arm_detail=="HFNC",hi]),
           high=100*(risks[arm_detail=="BiPAP",hi]-risks[arm_detail=="HFNC",lo]))
   list(airway=tab,diagnostics=diag,failure=risks,rd_scenario_pp=rd)
 }
 ans <- list(agreement=agree,unweighted_cross=k[, .N,by=.(arm_detail,a1,a2)],sample_ipw=summarize(k,"sample_ipw"))
 if(!is.null(population)) ans$sample_ipw_ow <- summarize(k,"sample_ipw_ow")
 ans
}
# Given a design-weighted estimate among parsable texts, bound the full-cohort acute-only share.
# For raw target. Specify lower and upper shares to include U in the upper scenario if desired.
intent_bounds <- function(known_low,known_high,readable,total){
 stopifnot(all(known_low>=0 & known_low<=known_high & known_high<=1),all(total>0 & readable>0 & readable<=total))
 data.table(lo=known_low*readable/total,hi=(known_high*readable+total-readable)/total)
}
# Multi-field form validator & per-field third-reader arbitration guard (M-B / F8)
review_guard <- function(reader1, reader2, task = c("C1", "C2"), third = NULL, coverage = NULL) {
  task <- match.arg(task)
  required <- if (task == "C1") {
    c("decision", "eligible_at_T", "exposure_support_verified", "airway_type", "airway_second", "late_to_index_discharge")
  } else {
    c("decision", "episode_link")
  }
  valid <- function(form, ref = NULL) {
    x <- copy(as.data.table(form))
    stopifnot(all(c("case_id", required, "evidence") %in% names(x)), !anyNA(x$case_id),
              !anyDuplicated(x$case_id), all(nzchar(trimws(as.character(x$case_id)))),
              !anyNA(x$evidence), all(nzchar(trimws(as.character(x$evidence)))))
    if (!is.null(ref)) {
      stopifnot(setequal(x$case_id, ref))
      x <- x[match(ref, x$case_id)]
    }
    ynu <- c("Y", "N", "U")
    if (task == "C2") {
      stopifnot(all(x$decision %in% c("acute", "routine", "mixed", "U")), all(x$episode_link %in% ynu),
                all(x$episode_link == "Y" | x$decision == "U"))
    } else {
      cv <- as.data.table(coverage)
      stopifnot(all(c("case_id", "to_sec") %in% names(cv)), !anyDuplicated(cv$case_id),
                all(x$case_id %in% cv$case_id), all(x$decision %in% ynu), all(x$eligible_at_T %in% ynu),
                all(x$late_to_index_discharge %in% c(ynu, "not_applicable")),
                all(x$exposure_support_verified %in% c("dedicated_niv", "icu_vent_niv", "hfnc_device_flow",
                                                       "label_only", "transport_or_transition", "conflict", "indeterminate")))
      end <- cv$to_sec[match(x$case_id, cv$case_id)]
      yes <- x$decision == "Y"
      tm  <- x$airway_second
      stopifnot(all(is.finite(end) & end >= 0), is.numeric(tm) || all(is.na(tm)),
                all(is.finite(tm[yes]) & tm[yes] > 0 & tm[yes] <= pmin(end[yes], 72 * 3600)),
                all(is.na(tm[!yes])), all(x$airway_type[yes] %in% c("intubation", "new_trach")),
                all(x$airway_type[!yes] %in% c("none", "preexisting_trach", "unknown")),
                # P0 fix: First incident airway >72 h is 'not_applicable' whenever to_sec <= 72h OR early decision == 'Y'.
                # Early decision == 'U' cannot be paired with late_to_index_discharge == 'Y' (cannot establish first incident).
                all((end <= 72 * 3600 | yes) == (x$late_to_index_discharge == "not_applicable")),
                !any(x$decision == "U" & x$late_to_index_discharge == "Y"))
    }
    x
  }
  a <- valid(reader1); b <- valid(reader2, a$case_id)
  stopifnot(nrow(a) > 0L)
  eq <- function(u, v) (is.na(u) & is.na(v)) | (!is.na(u) & !is.na(v) & u == v)
  dif <- rbindlist(lapply(required, function(j) {
    data.table(case_id = a$case_id, field = j, disagree = !eq(a[[j]], b[[j]]))
  }))
  ids <- unique(dif[disagree == TRUE, case_id])
  if (length(ids) > 0L && is.null(third)) return(list(ready = FALSE, conflicts = dif[disagree == TRUE]))
  final <- a[, c("case_id", required), with = FALSE]
  if (length(ids) > 0L) {
    t3 <- valid(third, ids)
    for (j in required) {
      ii <- match(dif[field == j & disagree == TRUE, case_id], a$case_id)
      if (length(ii)) set(final, ii, j, t3[[j]][match(a$case_id[ii], t3$case_id)])
    }
    test <- copy(final); test[, evidence := a$evidence]
    invisible(valid(test))
  } else {
    stopifnot(is.null(third) || nrow(third) == 0L)
  }
  list(ready = TRUE, final = final,
       agreement = dif[, .(n = .N, agreement = mean(!disagree)), by = field],
       conflicts = dif[disagree == TRUE],
       decision_third = final[case_id %in% dif[field == "decision" & disagree == TRUE, case_id], .(case_id, decision)])
}

field_summary <- function(ans, key, population = NULL) {
  stopifnot(isTRUE(ans$ready))
  k <- copy(as.data.table(key))
  if ("c1_stratum" %in% names(k)) setnames(k, "c1_stratum", "stratum")
  stopifnot(!anyDuplicated(k$case_id), setequal(k$case_id, ans$final$case_id),
            all(c("case_id", "arm_detail", "stratum", "stratum_N", "stratum_n") %in% names(k)),
            all(k$stratum_N >= k$stratum_n), all(k[, .(ok = all(stratum_n == .N) & uniqueN(stratum_N) == 1L), by = stratum]$ok))
  x <- merge(ans$final, k[, .(case_id, arm_detail, ipw = stratum_N / stratum_n)], by = "case_id")
  x[, ow := 1.0]
  if (!is.null(population)) {
    pp <- as.data.table(population)
    stopifnot("hadm_id" %in% names(k), all(c("hadm_id", "ow_v2", "arm_detail") %in% names(pp)),
              !anyDuplicated(k$hadm_id), !anyDuplicated(pp$hadm_id),
              nrow(pp) == sum(unique(k[, .(stratum, stratum_N)])$stratum_N))
    idx <- match(k$hadm_id[match(x$case_id, k$case_id)], pp$hadm_id)
    stopifnot(!anyNA(idx), all(pp$arm_detail[idx] == x$arm_detail), all(is.finite(pp$ow_v2[idx]) & pp$ow_v2[idx] > 0))
    x[, ow := pp$ow_v2[idx]]
  }
  rbindlist(lapply(setdiff(names(ans$final), c("case_id", "airway_second")), function(j) {
    out <- x[, .(n = .N, design = sum(ipw), overlap = sum(ipw * ow)), by = .(arm_detail, level = get(j))]
    out[, field := j]
    out[, design_pct := 100 * design / sum(design), by = arm_detail]
    out[, overlap_pct := if (is.null(population)) NA_real_ else 100 * overlap / sum(overlap), by = arm_detail]
    out[, .(field, arm_detail, level, n, design_pct, overlap_pct)]
  }))
}

# Pre-arbitration Cohen's kappa (nominal categories only; weights define target population; constant category -> NA_real_)
agreement_kappa <- function(x, y, w = rep(1.0, length(x))) {
  stopifnot(!anyNA(x), !anyNA(y), all(w > 0), all(is.finite(w)))
  if (!length(w)) return(data.table(n = 0L, observed = NA_real_, chance = NA_real_, kappa = NA_real_))
  w <- w / sum(w)
  cats <- union(x, y)
  po <- sum(w[x == y])
  pe <- sum(vapply(cats, function(j) sum(w[x == j]) * sum(w[y == j]), numeric(1L)))
  data.table(n = length(w), observed = po, chance = pe, kappa = if (pe >= 1 - 1e-12) NA_real_ else (po - pe) / (1 - pe))
}

# Single formal entry point for dual-reader adjudication (P0 closure):
#   1. Validates all fields via review_guard(); blocks estimate release if ANY required field has unresolved conflict.
#   2. Computes pre-arbitration nominal Cohen's kappa (sample, design-IPW, design-IPW*OW), timing absolute differences,
#      late-window applicability agreement, adjudicated field distributions (field_summary), Hajek IPW/IPW*OW estimates (judge),
#      and fixed-cohort stratified SRS finite-population difference estimator & SE for C1.
assess_adjudication <- function(key, reader1, reader2, task = c("C1", "C2"), third = NULL, coverage = NULL, population = NULL, full_population = NULL) {
  task <- match.arg(task)
  clean_f <- function(a) {
    if (is.null(a)) return(NULL)
    x <- copy(as.data.table(a))
    if ("airway_second" %in% names(x) && all(is.na(x$airway_second))) x[, airway_second := NA_real_]
    x
  }
  a <- clean_f(reader1); b <- clean_f(reader2); t3 <- clean_f(third)
  k <- copy(as.data.table(key))
  if ("c1_stratum" %in% names(k)) setnames(k, "c1_stratum", "stratum")
  stopifnot(!anyNA(k$case_id), !anyDuplicated(k$case_id), setequal(k$case_id, a$case_id))
  out <- review_guard(a, b, task = task, third = t3, coverage = coverage)
  if (!isTRUE(out$ready)) return(out) # Conflicts stay local; never release estimates until third reader resolves ALL fields.
  a <- a[match(k$case_id, case_id)]
  b <- b[match(k$case_id, case_id)]
  final <- out$final[match(k$case_id, case_id)]
  if (!is.null(population)) {
    population <- as.data.table(population)
    stopifnot(!anyNA(k$hadm_id), !anyNA(population$hadm_id), !anyDuplicated(k$hadm_id),
              !anyDuplicated(population$hadm_id), all(k$hadm_id %in% population$hadm_id))
  }
  est <- judge(k, a, b, third = out$decision_third, task = task, population = population)
  fields <- field_summary(out, k, population)
  ww <- list(sample = rep(1.0, nrow(k)), design = k$stratum_N / k$stratum_n)
  if (!is.null(population)) ww$design_ow <- ww$design * population$ow_v2[match(k$hadm_id, population$hadm_id)]
  cats <- if (task == "C1") c("decision", "eligible_at_T", "airway_type", "exposure_support_verified", "late_to_index_discharge") else c("decision", "episode_link")
  kap <- rbindlist(lapply(cats, function(j) {
    idx <- rep(TRUE, nrow(k))
    if (j == "late_to_index_discharge") idx <- a[[j]] != "not_applicable" & b[[j]] != "not_applicable"
    rbindlist(lapply(unique(k$arm_detail), function(g) {
      ii <- idx & k$arm_detail == g
      rbindlist(lapply(names(ww), function(nm) {
        v <- agreement_kappa(a[[j]][ii], b[[j]][ii], ww[[nm]][ii])
        v[, .(arm = g, field = j, target = nm, n, observed, chance, kappa)]
      }))
    }))
  }))
  times <- if (task == "C1") {
    hit <- a$decision == "Y" & b$decision == "Y"
    v <- abs(a$airway_second[hit] - b$airway_second[hit])
    data.table(both_positive = sum(hit), median_abs_seconds = if (length(v)) median(v) else NA_real_)
  } else NULL
  # Fixed-cohort, fixed-OW stratified SRS without-replacement difference estimator (second-stage sampling SE only)
  inc <- NULL
  if (task == "C1" && !is.null(population) &&
      all(c("fail_72h_prim", "death_72h", "reint_prim_72h") %in% names(population))) {
    pop <- copy(population)
    stopifnot(all(pop$fail_72h_prim %in% 0:1), all(pop$death_72h %in% 0:1), all(pop$reint_prim_72h %in% 0:1),
              all(pop$fail_72h_prim == as.integer(pop$death_72h == 1L | pop$reint_prim_72h == 1L)),
              all(is.finite(pop$ow_v2)), all(pop$ow_v2 > 0), all(pop$arm_detail %in% c("BiPAP", "HFNC")))
    pop[, signed := ifelse(arm_detail == "BiPAP", 1, -1) * 100 * ow_v2 / sum(ow_v2), by = arm_detail]
    base_rd <- sum(pop$signed * pop$fail_72h_prim)
    z <- pop[match(k$hadm_id, hadm_id)]
    stopifnot(all(z$death_72h == k$death_72h), all(z$reint_prim_72h == k$algo_reint_72h_acimv))
    inc <- rbindlist(lapply(c("low", "high"), function(scen) {
      positive <- final$decision == "Y" | (final$decision == "U" & z$arm_detail == if (scen == "low") "HFNC" else "BiPAP")
      change <- z$signed * (as.numeric(positive | z$death_72h == 1L) - z$fail_72h_prim)
      q <- data.table(stratum = k$stratum, N = k$stratum_N, diff_pp = change)
      ss <- q[, {
        nh <- .N; Nh <- N[1L]
        stopifnot(nh == Nh || nh > 1L)
        .(delta = Nh * mean(diff_pp), var_design = if (nh == Nh) 0.0 else Nh^2 * (1 - nh / Nh) * var(diff_pp) / nh)
      }, by = stratum]
      data.table(scenario = scen, algorithm_rd = base_rd, change_pp = sum(ss$delta),
                 scenario_rd = base_rd + sum(ss$delta), sampling_only_SE_pp = sqrt(sum(ss$var_design)))
    }))
  }
  app <- if (task == "C1") {
    data.table(group = k$arm_detail, A = a$late_to_index_discharge != "not_applicable",
               B = b$late_to_index_discharge != "not_applicable")[, .(
      n = .N, both_applicable = sum(A & B), both_inapplicable = sum(!A & !B), disagree = sum(A != B)
    ), by = group]
  } else NULL
  # Two-population C2 full-cohort intent bounds & Hájek linearized stratified-SRS SE (AUD-04 / R1-M4 / R3-M4):
  #   - population      = readable sampling frame (n=461) matching sum(stratum_N)
  #   - full_population = ALL eligible primary admissions (n=671) carrying has_note_text in {0,1} & ow_v2 > 0
  #   Returns BOTH overlap & hospitalization targets and BOTH acute_only & acute_or_mixed definitions.
  c2_scen <- NULL
  if (task == "C2" && !is.null(full_population)) {
    fp <- copy(as.data.table(full_population))
    stopifnot(all(c("arm_detail", "hadm_id", "ow_v2", "has_note_text") %in% names(fp)),
              all(fp$has_note_text %in% c(0, 1)), !anyNA(fp$hadm_id), !anyDuplicated(fp$hadm_id),
              all(is.finite(fp$ow_v2)), all(fp$ow_v2 > 0), setequal(fp$arm_detail, c("BiPAP", "HFNC")),
              all(k[, uniqueN(arm_detail), by = stratum]$V1 == 1L))
    fp_read <- fp[has_note_text == TRUE]
    stopifnot(all(k$hadm_id %in% fp_read$hadm_id))
    sizes <- unique(k[, .(arm_detail, stratum, stratum_N)])[, .(frame = sum(stratum_N)), by = arm_detail]
    sizes <- sizes[fp_read[, .(available = .N), by = arm_detail], on = "arm_detail"]
    stopifnot(nrow(sizes) == 2L, all(sizes$frame == sizes$available))
    est_c2 <- if (!is.null(population)) est else judge(k, a, b, third = out$decision_third, task = "C2", population = fp_read)
    calc_c2 <- function(weighted = TRUE, mixed = FALSE) {
      pop <- copy(fp)
      pop[, m := if (weighted) ow_v2 else 1.0]
      x <- pop[, .(n = .N, readable_n = sum(has_note_text), den = sum(m),
                   readable_mass = sum(m[has_note_text == TRUE])), by = arm_detail]
      tab <- if (weighted) est_c2$sample_ipw_ow$intent else est_c2$sample_ipw$intent
      ee <- tab[, .(L = sum(share[adjudicated == "acute"]) + as.integer(mixed) * sum(share[adjudicated == "mixed"]),
                    U = sum(share[adjudicated == "U"])), by = arm_detail]
      mm <- merge(x, ee, by = "arm_detail")
      stopifnot(nrow(mm) == 2L, all(mm$L + mm$U <= 1 + 1e-10))
      h <- copy(k)
      h[, response := final$decision]
      h[, mw := if (weighted) pop$ow_v2[match(hadm_id, pop$hadm_id)] else 1.0]
      ratio_se <- function(plus_u) {
        h[, yy := as.numeric(response == "acute" | (mixed & response == "mixed") | (plus_u & response == "U"))]
        h[, rr := weighted.mean(yy, mw * stratum_N / stratum_n), by = arm_detail]
        vv <- h[, {
          nh <- .N; Nh <- stratum_N[1L]
          .(var_part = if (nh == Nh) 0.0 else if (nh == 1L) NA_real_ else Nh^2 * (1 - nh / Nh) * var(mw * (yy - rr)) / nh,
            den_part = Nh * mean(mw))
        }, by = .(arm_detail, stratum)]
        se <- vv[, .(se = sqrt(sum(var_part)) / sum(den_part)), by = arm_detail]
        se$se[match(mm$arm_detail, se$arm_detail)] * mm$readable_mass / mm$den
      }
      sel <- ratio_se(FALSE); seh <- ratio_se(TRUE)
      bb <- intent_bounds(mm$L, pmin(mm$L + mm$U, 1), mm$readable_mass, mm$den)
      mm[, .(arm_detail, n, readable_n, target = if (weighted) "overlap" else "hospitalizations",
             outcome = if (mixed) "acute_or_mixed" else "acute_only",
             coverage = readable_mass / den, readable_lower = L, readable_upper = pmin(1, L + U),
             full_lower = bb$lo, full_upper = bb$hi, sampling_se_low = sel, sampling_se_high = seh)]
    }
    c2_scen <- rbindlist(list(calc_c2(TRUE, FALSE), calc_c2(FALSE, FALSE), calc_c2(TRUE, TRUE), calc_c2(FALSE, TRUE)))
  }
  list(ready = TRUE, adjudication = est, fields = fields, pre_arbitration = kap,
       time = times, late_applicability = app, fixed_cohort_audit = inc,
       intent_scenarios = c2_scen)
}

test_adjudication <- function(){
 ids <- paste0("demo",1:4)
 k <- data.table(case_id=ids,hadm_id=1:4,arm_detail=rep(c("BiPAP","HFNC"),each=2),stratum=1:4,
                 stratum_N=1L,stratum_n=1L,death_72h=c(0,0,1,0),algo_reint_72h_naive=c(1,1,0,0),algo_reint_72h_acimv=c(1,0,0,0))
 f <- blank_cases(ids)
 f$reader1[,decision:=c("Y","U","N","N")]; f$reader2[,decision:=c("N","U","N","N")]
 pop <- k[,.(hadm_id,arm_detail,ow_v2=1)]
 stopifnot(inherits(try(judge(k,f$reader1,f$reader2),silent=TRUE),"try-error"))
 j <- judge(k,f$reader1,f$reader2,data.table(case_id=ids[1],decision="Y"),population=pop)
 stopifnot(all(j$sample_ipw_ow$rd_scenario_pp==c(0,50)))
 x <- data.table(case_id=ids,decision=c("acute","routine","mixed","U"))
 a <- judge(k,x,x,task="C2")
 stopifnot(nrow(a$sample_ipw$intent)==4)
 t0 <- as.POSIXct("2020-01-01",tz="UTC")
 m <- data.table(case_id=ids,E=t0-3600,T=t0,exit=t0+120*3600)
 e <- data.table(case_id=ids[1],t=t0+c(0,72*3600,72*3600+1,100*3600),kind="demo",value="a || b")
 stopifnot(identical(timeline(e,m)$events$window,c("E_to_T","postT_through_72h",rep("after72h_to_exit",2))))
 stopifnot("exposure_support_verified" %in% names(f$reader1))
 # Multi-field review_guard(), field_summary(), agreement_kappa() & assess_adjudication() synthetic integration tests (P0)
 ok_run <- function(expr) !inherits(try(force(expr), silent = TRUE), "try-error")
 g1 <- data.table(case_id=c("d1","d2"),decision=c("N","Y"),evidence="synthetic",eligible_at_T="Y",
                  exposure_support_verified=c("hfnc_device_flow","icu_vent_niv"),airway_type=c("none","intubation"),
                  airway_second=c(NA_real_,7200),late_to_index_discharge=c("N","not_applicable"))
 cv2 <- data.table(case_id=g1$case_id,to_sec=350000)
 g2 <- copy(g1); g2[1,exposure_support_verified:="label_only"]; g2[2,eligible_at_T:="U"]
 tmp <- review_guard(g1,g2,coverage=cv2)
 stopifnot(!tmp$ready,nrow(tmp$conflicts)==2L)
 z <- review_guard(g1,g2,third=g1,coverage=cv2)
 stopifnot(z$ready,nrow(z$decision_third)==0L)
 kg <- data.table(case_id=g1$case_id,arm_detail=c("HFNC","BiPAP"),stratum=1:2,stratum_n=1L,stratum_N=1L,hadm_id=1:2)
 popg <- data.table(hadm_id=1:2,arm_detail=kg$arm_detail,ow_v2=c(0.4,0.5))
 stopifnot(all(field_summary(z,kg,popg)$overlap_pct==100))
 bad <- copy(g1); bad[2,airway_second:=0]
 stopifnot(!ok_run(review_guard(g1,bad,coverage=cv2)))
 # Full 4-case assess_adjudication() + 71/72/73h x Y/N/U boundary + U/Y rejection + kappa + finite-population SE tests
 cv4 <- data.table(case_id=c("a","b","c","d"),to_sec=c(360000,360000,259200,360000))
 k4 <- data.table(case_id=cv4$case_id,hadm_id=1:4,arm_detail=c("BiPAP","BiPAP","HFNC","HFNC"),stratum=c("d","d","n","n"),
                  stratum_N=c(2L,2L,4L,4L),stratum_n=2L,algo_reint_72h_naive=c(1,1,0,0),algo_reint_72h_acimv=c(0,0,0,0),death_72h=c(0,0,0,1))
 a4 <- data.table(case_id=cv4$case_id,decision=c("Y","N","N","N"),evidence="demo",eligible_at_T="Y",
                  airway_type=c("intubation","none","none","none"),
                  exposure_support_verified=c("icu_vent_niv","label_only","hfnc_device_flow","hfnc_device_flow"),
                  airway_second=c(7200,NA_real_,NA_real_,NA_real_),
                  late_to_index_discharge=c("not_applicable","N","not_applicable","N"))
 alt4 <- copy(a4); alt4[1,exposure_support_verified:="label_only"]
 stopifnot(!assess_adjudication(k4,a4,alt4,coverage=cv4)$ready)
 ans4 <- assess_adjudication(k4,a4,alt4,third=a4[1],coverage=cv4)
 stopifnot(ans4$ready, nrow(ans4$pre_arbitration)>0L, ans4$time$median_abs_seconds==0, sum(ans4$late_applicability$both_applicable)==2L)
 b4_bad <- copy(a4); b4_bad[1,late_to_index_discharge:="N"]
 stopifnot(!ok_run(assess_adjudication(k4,b4_bad,b4_bad,coverage=cv4)))
 invalid_uy <- copy(a4); invalid_uy[4,c("decision","late_to_index_discharge"):=list("U","Y")]
 stopifnot(!ok_run(assess_adjudication(k4,invalid_uy,invalid_uy,coverage=cv4)))
 for (h in c(71,72,73)) for (dec in c("Y","N","U")) {
   vc <- copy(cv4); vc[1,to_sec:=h*3600]
   xx <- copy(a4)
   if (dec != "Y") xx[1,c("decision","airway_second","airway_type"):=list(dec,NA_real_,"none")]
   xx[1,late_to_index_discharge:=if (h<=72 || dec=="Y") "not_applicable" else "U"]
   stopifnot(assess_adjudication(k4,xx,xx,coverage=vc)$ready)
   xx[1,late_to_index_discharge:=if (h<=72 || dec=="Y") "N" else "not_applicable"]
   stopifnot(!ok_run(assess_adjudication(k4,xx,xx,coverage=vc)))
 }
 kk <- agreement_kappa(c("N","N","Y","Y"), c("N","N","Y","N"), rep(1,4))
 stopifnot(kk$observed==0.75, kk$chance==0.5, kk$kappa==0.5, is.na(agreement_kappa("N","N",1)$kappa))
 pp4 <- data.table(hadm_id=1:6,arm_detail=c(k4$arm_detail,"HFNC","HFNC"),ow_v2=seq(0.1,0.6,0.1),
                   death_72h=c(0L,0L,0L,1L,0L,0L),reint_prim_72h=0L,fail_72h_prim=c(0L,0L,0L,1L,0L,0L))
 ch4 <- assess_adjudication(k4,a4,a4,coverage=cv4,population=pp4)$fixed_cohort_audit
 stopifnot(all(abs(ch4$change_pp - 100/3) < 1e-7), all(ch4$sampling_only_SE_pp == 0))
 w4 <- copy(a4); w4[3L,c("decision","airway_type"):=list("U","unknown")]
 res4 <- assess_adjudication(k4,w4,w4,coverage=cv4,population=pp4)$fixed_cohort_audit
 stopifnot(res4$scenario_rd[1] < res4$scenario_rd[2], abs(res4$sampling_only_SE_pp[1] - sqrt(2)*100/6) < 1e-6)
 q2 <- data.table(case_id=k4$case_id,decision=c("acute","mixed","U","routine"),episode_link=c("Y","Y","N","Y"),evidence="demo")
 stopifnot(assess_adjudication(k4,q2,q2,"C2",population=pp4)$ready)
 q2[3,decision:="acute"]; stopifnot(!ok_run(assess_adjudication(k4,q2,q2,"C2")))
 # Two-population C2 full-cohort coverage bounds & linearized SE tests (AUD-04 / R1-M4 / R3-M4; synthetic 6 readable in 9 total)
 p9 <- data.table(hadm_id=1:9,arm_detail=c("BiPAP","BiPAP",rep("HFNC",4),"BiPAP","HFNC","HFNC"),
                  ow_v2=c(.2,.3,.1,.2,.3,.4,.5,.2,.3),has_note_text=1:9<=6)
 k9 <- data.table(case_id=letters[1:4],hadm_id=1:4,arm_detail=p9$arm_detail[1:4],stratum=c("B","B","H","H"),
                  stratum_n=2L,stratum_N=c(2L,2L,4L,4L))
 a9 <- data.table(case_id=k9$case_id,decision=c("acute","mixed","U","routine"),episode_link=c("Y","Y","N","Y"),evidence="synthetic")
 eq8 <- function(x,y) isTRUE(all.equal(x,y,tolerance=1e-8,check.attributes=FALSE))
 stopifnot(!ok_run(assess_adjudication(k9,a9,a9,task="C2",population=p9))) # full 9-row cohort rejected as readable frame
 c2_res <- assess_adjudication(k9,a9,a9[4:1],task="C2",population=p9[has_note_text==TRUE],full_population=p9)
 v9 <- c2_res$intent_scenarios
 r9 <- v9[arm_detail=="BiPAP" & target=="overlap" & outcome=="acute_only"]
 h9 <- v9[arm_detail=="HFNC" & target=="overlap" & outcome=="acute_only"]
 stopifnot(c2_res$ready, eq8(r9$coverage,0.5), eq8(r9$full_lower,0.2), eq8(r9$full_upper,0.7), r9$sampling_se_low==0,
           eq8(h9$coverage,2/3), eq8(h9$full_lower,0), eq8(h9$full_upper,5/9), h9$sampling_se_high>0,
           eq8(v9[arm_detail=="BiPAP" & target=="overlap" & outcome=="acute_or_mixed", full_upper], 1))
 w9 <- assess_adjudication(k9,a9,a9,task="C2",population=p9[has_note_text==TRUE],full_population=p9[has_note_text==TRUE])$intent_scenarios
 stopifnot(eq8(w9$full_lower, w9$readable_lower), eq8(w9$full_upper, w9$readable_upper))
 b9 <- copy(a9); b9[2, decision := "acute"]
 stopifnot(!assess_adjudication(k9,a9,b9,task="C2",population=p9[has_note_text==TRUE],full_population=p9)$ready,
           assess_adjudication(k9,a9,b9,task="C2",third=a9[2],population=p9[has_note_text==TRUE],full_population=p9)$ready)
 cat("PASS: synthetic C1/C2, assess_adjudication (incl. two-pop C2 bounds & SE), multi-field review_guard, pre-arbitration kappa, 71/72/73h boundary, U+Y rejection & finite-pop SE tests. No real review results.\n")
}
if(sys.nframe()==0L)test_adjudication()
