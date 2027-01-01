test_that('dataRegister class', {
  a <- drugRegister(FILE_NO_DR)
  expect_contains(names(attributes(a)), c('rqcr'))
  expect_true(is.dataRegister(a))
  expect_false(is.dataRegister(tibble(A=1:3)))
  # check ways of setting column references
  expect_error(setColumns(a, individual=Lopenummer_NPR, individuall=abc))
  setColumns(a, individual=Lopenummer_NPR)
  expect_error(setColumn(a, 'individuall', 'Lopenummer_NPR'))
  expect_equal(getColumn(a, 'individual'), 'Lopenummer_NPR')
  unsetColumns(a, individual)
  expect_error(getColumn(a, 'individual'))

  # Check attributes
  expect_equal(registerType(a), 'drugRegister')
  a <- a %>% mutate(abc=1)
  expect_equal(registerType(a), 'drugRegister')
  expect_equal(class(a), c("dataRegister", "data.table", "data.frame"))
  expect_error(getColumn(a, 'IID'))
  col1 <- colnames(a)
  # Columns are renamed here due to the configuration file
  a <- configure(a, 'data/no-drug-register.yaml')
  col2 <- colnames(a)
  expect_equal(length(col1), length(col2))
  expect_equal(getColumn(a, 'individual'), 'IID')
  expect_equal(class(a), c("dataRegister", "data.table", "data.frame"))

  ### Perform tests to ensure that class attributes are preserved
  # Class is preserved with bind_rows
  a <- drugRegister(tibble(A=1:3, B=1))
  expect_equal(class(a), c('dataRegister', 'tbl_df', 'tbl', 'data.frame'))
  a <- a %>% bind_rows(data.frame(A=4,B=2))
  expect_equal(class(a), c('dataRegister', 'tbl_df', 'tbl', 'data.frame'))
  a <- data.frame(A=1:3, B=1)
  b <- drugRegister(a)
  b <- left_join(b, tibble(A=1,C=2), join_by(A))
  expect_equal(class(b), c('dataRegister', 'data.frame'))
  b <- b %>% mutate(D=2)
  expect_equal(class(b), c('dataRegister', 'data.frame'))
  b <- b %>% arrange(desc(A))
  expect_equal(class(b), c('dataRegister', 'data.frame'))
  b <- b %>% filter(A==1)
  expect_equal(class(b), c('dataRegister', 'data.frame'))
  a <- drugRegister(a)
  a <- logCheckpoint(a, 'Test', 1, 'Test')
  expect_equal(class(a), c('dataRegister', 'data.frame'))
  # Grouping
  a <- a %>% arrange(A) %>% group_by(A)
  expect_equal(class(a), c('dataRegister', 'grouped_df','tbl_df', 'tbl', 'data.frame'))
  a <- a %>% ungroup()
  expect_equal(class(a), c('dataRegister', 'tbl_df', 'tbl', 'data.frame'))
  expect_error(getLog(a))
})

test_that('drugRegister', {
  a <- drugRegister(FILE_NO_DR)
  expect_equal(class(a), c("dataRegister", "data.table", "data.frame"))
  logCheckpoint(a, 'Test', 1, 'Test')
  logReset(a)

  a <- configure(a, 'data/no-drug-register.yaml')

  # Logging
  expect_equal(getLog(a), NULL)
  a <- logExclusion(a, 'Individual', 1, 'Dislike')
  expect_equal(getLog(a), data.frame(action='Exclusion', what='Individual', statistic=1, description='Dislike'))
  expect_equal(class(a), c("dataRegister", "data.table", "data.frame"))

  # Exclusions
  expect_equal(getExclusions(a), NULL)
  a <- addExclusion(a, IID='I1', description='Test')
  expect_equal(getExclusions(a), list(list(description='Test', data=tibble(IID='I1'))))
  expect_equal(class(a), c("dataRegister", "data.table", "data.frame"))
  b <- applyExclusions(a, F)
  expect_equal(class(b), c('dataRegister',"data.table", "data.frame"))
  expect_equal(class(a), c("dataRegister", "data.table", "data.frame"))

  expect_equal(nrow(b), nrow(a) - 1)
  expect_false('I1' %in% b$IID)
  expect_contains(b$IID, c('I2', 'I3'))

  # Error because the atc code identifier (column) is misset
  a <- setColumn(a, 'code_atc', 'atcCode')
  expect_error(frequencyATC(a))
  a <- setColumn(a, 'code_atc', 'atcCode4')
  r <- frequencyATC(a)
  expect_equal(r$atcCode4, c('','N06B'))
  expect_equal(r$N, c(4,4))
  expect_equal(r$Percent, c(50,50), tolerance=.01)

  a <- renameColumns(a, NO_NAMES$DRUG_REGISTER$English, NO_NAMES$DRUG_REGISTER$Delivery, F)
  # Index observations
  a <- a %>% indexObservations()
  expect_equal(a$i, 1:8)
  a <- a %>% indexObservations(IID, .nameMax='I')
  expect_equal(a$i, c(1,1,1,2,1,1,2,3))
  expect_equal(a$I, c(1,1,2,2,1,3,3,3))
  ### Merge periods
  a <- subset(a, dateDelivery != 'x')
  expect_equal(getMergedPeriods(a), tibble(IID=c('I1','I2','I3','I4','I5','I5','I5'), date=c('2024-12-31','2025-01-03','2025-01-03','2020-05-30', '2018-06-30','2018-08-05','2018-07-01'),
                                           days=c(1,2,-1, NA,NA,NA,NA)))
  dta <- tibble(id=c(1,1,1,2,2),
                date=c('2000-01-01', '2000-01-05', '2000-01-10', '2020-12-30', '2021-01-02'),
                days=c(4, 4, 4, 4, 2))
  a <- drugRegister(dta)
  a <- setColumn(a, 'individual', 'id')
  a <- setColumn(a, 'dispensation_date', 'date')
  a <- setColumn(a, 'dispensation_days', 'days')
  periods <- getMergedPeriods(a)
  expect_equal(periods, tibble(id=c(1,1,2), date=c('2000-01-01','2000-01-10','2020-12-30'), days=c(8,4,6)))
})

test_that('imputeIndications', {
  # Note that current functioning only imputes groups in which a single indication is availble.
  dta <- tibble(tid=1:8, iid=c(1,1,1,2,2,3,3,3),
                date=c('2001-01-01','2001-02-01','2001-03-01','2020-01-01','2020-01-10','2021-03-01','2021-01-01','2021-01-10'),
                indication=c('A',NA,NA, 'B','B','A','C',NA))
  dta <- drugRegister(dta)
  setColumn(dta, 'individual', 'iid')
  setColumn(dta, 'dispensation_date','date')
  dta$date <- lubridate::as_date(dta$date)
  res <- imputeIndications(dta)
  expect_equal(colnames(res), c('tid','iid','date','indication','imputed'))
  expect_equal(res$iid, dta$iid)
  expect_equal(res$indication, c(rep('A',3),'B','B', 'A','C',NA))
  expect_equal(res$imputed, c(c(0,1,1),rep(0,5)))
  # Limit imputations in time
  res <- imputeIndications(dta, .limit=31)
  expect_equal(res$iid, dta$iid)
  expect_equal(res$indication, c('A','A',NA,'B','B', 'A','C','C'))
  expect_equal(res$imputed, c(c(0,1),rep(0,5),1))
})

test_that('getDrugIndications', {
  ### Get indications
  a <- drugRegister(FILE_NO_DR, 'data/no-drug-register.yaml')
  # FIX: Why is it already renamed?
  a <- renameColumns(a, NO_NAMES$DRUG_REGISTER$Norwegian, NO_NAMES$DRUG_REGISTER$Delivery)
  expect_equal(registerType(a), 'drugRegister')
  dtaInd <- getDrugIndications(a)
  #print(a)
  expect_equal(registerType(dtaInd), 'drugRegister')
  expect_equal(registerType(a), 'drugRegister')
  expect_equal(dtaInd$indication, c('F90', 'P81', 'F14', 'P70', NA,'F90',NA,'F30'))
  # Load patient data
  npr <- patientRegister(FILE_NO_NPR, 'data/no-patient-register.yaml')
  expect_equal(registerType(npr), 'patientRegister')
  expect_equal(getColumn(npr, 'individual'), 'lopenr')
  expect_error(getDrugIndications(npr), 'The first argument should be of type drugRegister. Received patientRegister')
  expect_error(getDrugIndications(a, a), 'Data passed in `...` should be of type patientRegister. Received drugRegister')
  tmp <- getDrugIndications(a, npr)
  #print(tmp)
  expect_equal(tmp$indication, c('F90','P81','F14','P70','F90','F90',NA,'F30'))
  expect_equal(tmp$indicationSource, c(rep('drugRegister', 4),'patientRegister (argument 2)','drugRegister',NA,'drugRegister'))
  # This should remain the same with imputation
  a <- a %>% mutate(dateDelivery=case_when(!isDate(dateDelivery) ~ NA, .default=dateDelivery), dateDelivery=lubridate::as_date(dateDelivery))
  tmp <- getDrugIndications(a, npr, impute=60)
  expect_equal(tmp$tid, c(1:8))
  expect_equal(tmp$indication, c('F90','P81','F14','P70','F90','F90',NA,'F30'))
  expect_equal(tmp$indicationSource, c(rep('drugRegister', 4), 'patientRegister (argument 2)', 'drugRegister',NA,'drugRegister'))
  # Limit days
  tmp <- getDrugIndications(a, npr, impute=60, days=5)
  expect_equal(tmp$tid, c(1:8))
  expect_equal(tmp$indication, c('F90','P81','F14','P70',NA,'F90',NA,'F30'))
  expect_equal(tmp$indicationSource, c(rep('drugRegister', 4), NA,'drugRegister',NA, 'drugRegister'))
  # Errors
  expect_error(getDrugIndications(a, npr, impute=60, days=5:7), 'days should either be a single number or an upper and lower limit')
  # Limit diagnoses
  tmp <- getDrugIndications(a, npr, impute=60, diagnoses=c('F10', 'F11'))
  expect_equal(tmp$tid, c(1:8))
  expect_equal(tmp$indication, c('F90','P81','F14','P70',NA,'F90',NA,'F30'))
  expect_equal(tmp$indicationSource, c(rep('drugRegister', 4),NA, 'drugRegister',NA, 'drugRegister'))

  # Add another source (the filtering performed above causes the npr object to loose attributes)
  pd2 <- patientRegister(FILE_NO_NPR, 'data/no-patient-register.yaml')
  b <- tibble(A=1:20)
  expect_warning(tmp <- getDrugIndications(a, pd2, b, impute=60), 'Argument "b" is not of class dataRegister. Skipping...')
  expect_equal(tmp$tid, c(1:8))
  expect_equal(tmp$indication, c('F90','P81','F14','P70','F90','F90',NA,'F30'))
  expect_equal(tmp$indicationSource, c(rep('drugRegister', 4), 'patientRegister (argument 2)','drugRegister',NA,'drugRegister'))
  b <- tibble(lopenr=c('I5','I2'), diagnos=c('F30','E10'), dato=c('2018-08-01','2025-01-01'))
  b <- patientRegister(b)

  tmp <- getDrugIndications(a, pd2, b)
  expect_equal(tmp$tid, 1:8)
  expect_equal(tmp$indicationSource, c(rep('drugRegister', 4), 'patientRegister (argument 2)', 'drugRegister', 'patientRegister (argument 3)', 'drugRegister'))
  tmp <- tmp %>% filter(tid %in% c(5,7)) %>% select(IID, indicationSource, indication)
  tmpExp <- data.table::data.table(IID=c('I4', 'I5'), indicationSource=c('patientRegister (argument 2)', 'patientRegister (argument 3)'), indication=c('F90','F30'))
  expect_equal(tmp, drugRegister(tmpExp))

  tmp <- getDrugIndications(a, pd2, b, diagnoses=c('F90'))
  expect_equal(tmp$tid, 1:8)
  expect_equal(tmp$indicationSource, c(rep('drugRegister', 4), 'patientRegister (argument 2)', 'drugRegister', NA, 'drugRegister'))
  tmp <- tmp %>% filter(tid %in% c(5)) %>% select(IID, indicationSource, indication)
  tmpExp <- data.table::data.table(IID=c('I4'), indicationSource=c('patientRegister (argument 2)'), indication=c('F90'))
  expect_equal(tmp, drugRegister(tmpExp))
})

test_that('renameColumns', {
  fileIn <- dataPDRCreate()
  dta <- read.csv(FILE_NO_DR)
  dta2 <- renameColumns(dta, NO_NAMES$DRUG_REGISTER$Norwegian, NO_NAMES$DRUG_REGISTER$Delivery, verbose=F)
  expect_equal(dta2$lopenr, dta$Lopenummer_NPR)
  cols <- colnames(dta)
  mtches <- match(NO_NAMES$DRUG_REGISTER$Delivery, cols)
  cols2 <- colnames(dta2)
  expect_equal(cols2[mtches], NO_NAMES$DRUG_REGISTER$Norwegian)
  dta2 <- renameColumns(dta, NO_NAMES$DRUG_REGISTER$English, NO_NAMES$DRUG_REGISTER$Delivery, verbose=F)
  cols <- colnames(dta)
  colsEn <- NO_NAMES$DRUG_REGISTER$English
  colsEn[is.na(colsEn)] <- NO_NAMES$DRUG_REGISTER$Delivery[is.na(colsEn)]
  mtches <- match(colsEn, cols)
  cols2 <- colnames(dta2)
  expect_equal(cols2[mtches], colsEn[mtches])
  # No overlap should keep everything as is
  dta3 <- data.frame(A=1,B=2)
  expect_equal(renameColumns(dta3, NO_NAMES$DRUG_REGISTER$Norwegian, NO_NAMES$DRUG_REGISTER$Delivery), dta3)
})
