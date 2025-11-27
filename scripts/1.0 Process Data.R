
# Load Libraries, etc. ----------------------------------------------------

source('scripts/0.0 Libraries and Functions.R')

# Read in Data ------------------------------------------------------------

# Master sheet of included studies
master_sheet = read.xlsx('data/infant_meta_master.xlsx') %>%
  mutate(is_infant = as.numeric(InclusionAgeMax <= 1))

# P(Any)
mm_dat = master_sheet %>%
  filter(!is.na(pAny)) %>%
  mutate(X = round(n*pAny/100), pabuse = pAny, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# P(Shaking)
shaking_dat = master_sheet %>%
  filter(!is.na(pShaking)) %>%
  mutate(X = round(n*pShaking/100), pabuse = pShaking, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# P(Smothering)
smothering_dat = master_sheet %>%
  filter(!is.na(pSmothering)) %>%
  mutate(X = round(n*pSmothering/100), pabuse = pSmothering, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# p(Hit on Bottom w/ Object): 1 Included Estimate
bottomobj_dat = master_sheet %>%
  filter(!is.na(pHitonBottomObject)) %>%
  mutate(X = round(n*pHitonBottomObject/100), pabuse = pHitonBottomObject, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# p(Hit)
hit_dat = master_sheet %>%
  filter(!is.na(pHit)) %>%
  mutate(X = round(n*pHit/100), pabuse = pHit, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# P(Spanking)
spanking_dat = master_sheet %>%
  filter(!is.na(pSpanking)) %>%
  mutate(X = round(n*pSpanking/100), pabuse = pSpanking, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Burning only has 1
burning_dat = master_sheet %>%
  filter(!is.na(pBurning)) %>%
  mutate(X = round(n*pBurning/100), pabuse = pBurning, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Choking only has 1
choke_dat = master_sheet %>%
  filter(!is.na(pChoking)) %>%
  mutate(X = round(n*pChoking/100), pabuse = pChoking, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# p(Slapping): NOTE: Minor slapping is below
slapping_dat = master_sheet %>%
  filter(!is.na(pSlapping)) %>%
  mutate(X = round(n*pSlapping/100), pabuse = pSlapping, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# p(Slapping Minor): e.g., on wrist, only has 2
slapping_minor_dat = master_sheet %>%
  filter(!is.na(pSlapMinor)) %>%
  mutate(X = round(n*pSlapMinor/100), pabuse = pSlapMinor, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Pinching has 0
# pinch_dat = (Not Run)

# Pushing has 2
push_dat = master_sheet %>%
  filter(!is.na(pPush)) %>%
  mutate(X = round(n*pPush/100), pabuse = pPush, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Biting has 2
biting_dat =  master_sheet %>%
  filter(!is.na(pBit)) %>%
  mutate(X = round(n*pBit/100), pabuse = pBit, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Kicking has 2, all 0's
kick_dat = master_sheet %>%
  filter(!is.na(pKick)) %>%
  mutate(X = round(n*pKick/100), pabuse = pKick, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Punching has 2
punch_dat = master_sheet %>%
  filter(!is.na(pPunch)) %>%
  mutate(X = round(n*pPunch/100), pabuse = pPunch, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Hit with object has 2 but both 0's
hitobj_dat = master_sheet %>%
  filter(!is.na(pHitObject)) %>%
  mutate(X = round(n*pHitObject/100), pabuse = pHitObject, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Beating has 1
beat_dat =  master_sheet %>%
  filter(Inclusion==1, !is.na(n), !is.na(pBeat)) %>%
  mutate(X = round(n*pBeat/100), pabuse = pBeat, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Throwing has 2
throw_dat = master_sheet %>%
  filter(!is.na(pThrowKnock)) %>%
  mutate(X = round(n*pThrowKnock/100), pabuse = pThrowKnock, eid = 1:n()) %>%
  select(-nMothersFull:-nFathersInterest, -pShaking:-nAny, -nDem) # Remove some unused, messy columns

# Remove High Bias --------------------------------------------------------

mm_dat_noHigh = mm_dat %>% 
  filter(RiskofBias != 'High')


# Remove Spanking ---------------------------------------------------------

mm_dat_noSpank = mm_dat %>% 
  filter(pany_has_minor == 0)
