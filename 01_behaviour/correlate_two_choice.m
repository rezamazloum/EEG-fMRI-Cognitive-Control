%% Two-choice vs GNG analysis (subject list locked to 50 IDs)
clear; clc;

dataDir = fullfile('outputs','behaviour');
csvPath = fullfile(dataDir, 'two_choice_discrimination_summary.csv');
matPath = fullfile('data','behaviour','Accuracy.mat');

% ===== Your exact 50-subject order (row 1..50 in A must match this) =====
ids = readtable(fullfile('data','accuracy_row_order.csv'),'TextType','string');
subjectList = cellstr(ids.SubjectID);
assert(numel(subjectList)==50 && numel(unique(subjectList))==50,'Expected 50 unique IDs in matrix row order');

% Column labels for A (7 GNG accuracy columns)
gngLabels = { ...
  'Responded_Supraliminal_Go', ...
  'Inhibited_Supraliminal_NOGO', ...
  'Responded_Supraliminal_NOGO', ...
  'Inhibited_Subliminal_NOGO', ...
  'Responded_Subliminal_NOGO', ...
  'Responded_Subliminal_Go', ...
  'Responded_Catch'};

outCorrCsv  = fullfile(dataDir, 'corr_twochoice_vs_GNG.csv');
outCorrMat  = fullfile(dataDir, 'corr_twochoice_vs_GNG.mat');
outHighCsv  = fullfile(dataDir, 'high_twochoice_subjects.csv');
alpha = 0.05;

%% 1) Read two-choice CSV (handle NA, delimiters; normalize IDs like VP010zz)
try
    T = readtable(csvPath, 'Delimiter','\t', 'TreatAsEmpty',{'NA','NaN',''});
catch
    T = readtable(csvPath, 'TreatAsEmpty',{'NA','NaN',''});
end
if width(T)==1
    T = readtable(csvPath, 'Delimiter',',', 'TreatAsEmpty',{'NA','NaN',''});
end
for k=1:numel(T.Properties.VariableNames)
    T.Properties.VariableNames{k} = lower(T.Properties.VariableNames{k});
end
needed = {'subid','subject_num','n_trials','accuracy','avg_rt'};
miss = setdiff(needed, T.Properties.VariableNames);
if ~isempty(miss), error('CSV missing columns: %s', strjoin(miss, ', ')); end

% Coerce numerics (older MATLABs may import as cellstr)
toNum = @(x) str2double(string(x));
if ~isnumeric(T.subject_num), T.subject_num = toNum(T.subject_num); end
if ~isnumeric(T.n_trials),    T.n_trials    = toNum(T.n_trials);    end
if ~isnumeric(T.accuracy),    T.accuracy    = toNum(T.accuracy);    end  % 0..1
if ~isnumeric(T.avg_rt),      T.avg_rt      = toNum(T.avg_rt);      end

% Normalize subid by extracting VPxxx token (handles VP010zz → VP010)
norm_subid = cell(height(T),1);
norm_num   = nan(height(T),1);
for i=1:height(T)
    s = char(string(T.subid(i)));
    tok = regexp(s,'(VP\d{3})','tokens','once');
    if ~isempty(tok)
        norm_subid{i} = tok{1};
        norm_num(i)   = str2double(tok{1}(3:5));
    else
        norm_subid{i} = s;
    end
end
T.subid = norm_subid;

% If subject_num missing/inconsistent, derive from subid
bad = isnan(T.subject_num) | (~isnan(norm_num) & T.subject_num~=norm_num);
T.subject_num(bad) = norm_num(bad);

%% 2) Load GNG Accuracy matrix and force to 50x7 double
S = load(matPath);
A = [];
fn = fieldnames(S);
for i=1:numel(fn)
    v = S.(fn{i});
    if isnumeric(v)
        if isequal(size(v), [50,7]), A = double(v); break
        elseif isequal(size(v), [7,50]), A = double(v)'; break
        end
    end
end
if isempty(A), error('Accuracy.mat must contain a 50x7 (or 7x50) numeric matrix.'); end

%% 3) Map two-choice rows to your subjectList order
% Build a lookup: subid -> row index (1..50)
[isMem, idxInList] = ismember(T.subid, subjectList);  % idxInList = 0 if not in list
T = T(isMem, :);
idxInList = idxInList(isMem);

% If duplicates per subject, keep the first and warn
[~, firstIdx] = unique(idxInList, 'stable');
if numel(firstIdx) < numel(idxInList)
    dupRows = setdiff(1:numel(idxInList), firstIdx);
    dupSubs = unique(idxInList(dupRows));
    warnList = strjoin(subjectList(dupSubs), ', ');
    warning('Duplicate two-choice rows for: %s (keeping first occurrence).', warnList);
    T         = T(firstIdx, :);
    idxInList = idxInList(firstIdx);
end

% Initialize aligned vectors (50x1) and fill at mapped rows
twoAcc = nan(50,1);  % 0..1
twoRT  = nan(50,1);  % seconds
twoAcc(idxInList) = T.accuracy(:);
twoRT(idxInList)  = T.avg_rt(:);

% Report which of the 50 subjects are missing from the two-choice CSV
allMask = true(50,1); allMask(idxInList) = false;
missingFromCSV = subjectList(allMask);
if any(allMask)
    fprintf('Missing two-choice subjects (not found in CSV): %s\n', strjoin(missingFromCSV, ', '));
else
    fprintf('Two-choice CSV covers all 50 subjects in the list.\n');
end

%% 4) Correlations (Pearson & Spearman)
pairs = cell(14,1);
rP = nan(14,1); pP = nan(14,1); nP = nan(14,1);
rS = nan(14,1); pS = nan(14,1); nS = nan(14,1);

row = 0;
for j = 1:7
    % twoAcc vs A(:,j)
    row = row+1; pairs{row} = sprintf('twoAcc vs %s', gngLabels{j});
    xa = twoAcc(:); ya = A(:,j); ya = ya(:);
    m = ~isnan(xa) & ~isnan(ya);
    nP(row) = sum(m);
    if nP(row) >= 3 && std(xa(m))>0 && std(ya(m))>0
        [R,P] = corr(xa(m), ya(m), 'type','Pearson');  rP(row)=R; pP(row)=P;
        [R,P] = corr(xa(m), ya(m), 'type','Spearman'); rS(row)=R; pS(row)=P;
        nS(row) = nP(row);
    end

    % twoRT vs A(:,j)
    row = row+1; pairs{row} = sprintf('twoRT  vs %s', gngLabels{j});
    xr = twoRT(:);  yr = A(:,j); yr = yr(:);
    m = ~isnan(xr) & ~isnan(yr);
    nP(row) = sum(m);
    if nP(row) >= 3 && std(xr(m))>0 && std(yr(m))>0
        [R,P] = corr(xr(m), yr(m), 'type','Pearson');  rP(row)=R; pP(row)=P;
        [R,P] = corr(xr(m), yr(m), 'type','Spearman'); rS(row)=R; pS(row)=P;
        nS(row) = nP(row);
    end
end

%% 5) Multiple-comparison corrections (Bonferroni + BH-FDR)
pBonf_Pear = nan(size(pP));  pBonf_Spea = nan(size(pS));
pFDR_Pear  = nan(size(pP));  pFDR_Spea  = nan(size(pS));
vP = ~isnan(pP); mP = sum(vP);
vS = ~isnan(pS); mS = sum(vS);

if mP>0, pBonf_Pear(vP) = min(pP(vP) * mP, 1); end
if mS>0, pBonf_Spea(vS) = min(pS(vS) * mS, 1); end

if mP>0
    [ps,ord] = sort(pP(vP)); ranks = (1:mP)';
    q = ps .* mP ./ ranks;
    for i = mP-1:-1:1, q(i) = min(q(i), q(i+1)); end
    tmp = nan(mP,1); tmp(ord) = min(q,1);
    pFDR_Pear(vP) = tmp;
end
if mS>0
    [ps,ord] = sort(pS(vS)); ranks = (1:mS)';
    q = ps .* mS ./ ranks;
    for i = mS-1:-1:1, q(i) = min(q(i), q(i+1)); end
    tmp = nan(mS,1); tmp(ord) = min(q,1);
    pFDR_Spea(vS) = tmp;
end

sig_bonf_pear = pBonf_Pear < alpha;
sig_fdr_pear  = pFDR_Pear  < alpha;
sig_bonf_spea = pBonf_Spea < alpha;
sig_fdr_spea  = pFDR_Spea  < alpha;

%% 6) Results table (sorted by Pearson p)
Results = table( ...
    pairs, ...
    rP, pP, pBonf_Pear, pFDR_Pear, sig_bonf_pear, sig_fdr_pear, nP, ...
    rS, pS, pBonf_Spea, pFDR_Spea, sig_bonf_spea, sig_fdr_spea, nS, ...
    'VariableNames', {'pair', ...
      'r_pearson','p_pearson','p_bonf_pearson','p_fdr_pearson','sig_bonf_pearson','sig_fdr_pearson','n_pearson', ...
      'r_spearman','p_spearman','p_bonf_spearman','p_fdr_spearman','sig_bonf_spearman','sig_fdr_spearman','n_spearman'});

Results = sortrows(Results, {'p_pearson','p_spearman'});

%% 7) High two-choice performers (>60%) with all 7 GNG accuracies
maskHigh = ~isnan(twoAcc) & (twoAcc > 0.60);
idxHigh  = find(maskHigh);

HighTbl = table( ...
    subjectList(idxHigh)', ...
    (str2double(regexprep(subjectList(idxHigh)','VP',''))), ...
    twoAcc(idxHigh)*100, ...
    A(idxHigh,1), A(idxHigh,2), A(idxHigh,3), A(idxHigh,4), A(idxHigh,5), A(idxHigh,6), A(idxHigh,7), ...
    'VariableNames', [{'subid','subject_num','twoChoice_accuracy_pct'}, gngLabels]);

HighTbl = sortrows(HighTbl, 'twoChoice_accuracy_pct', 'descend');

%% 8) Save & print
try
    writetable(Results, outCorrCsv);
catch
    warning('Could not write %s', outCorrCsv);
end
save(outCorrMat, 'Results', 'gngLabels', 'twoAcc', 'twoRT', 'A', 'subjectList', 'missingFromCSV');

writetable(HighTbl, outHighCsv);

fprintf('\n=== Correlations (two-choice accuracy & RT vs 7 GNG accuracies) ===\n');
disp(Results(:, {'pair','r_pearson','p_pearson','p_bonf_pearson','p_fdr_pearson','n_pearson'}));

fprintf('\n=== High two-choice performers (>60%%) ===\n');
if isempty(idxHigh), fprintf('None.\n'); else, disp(HighTbl); end

fprintf('\nSaved:\n  %s\n  %s\n  %s\n', outCorrCsv, outCorrMat, outHighCsv);
