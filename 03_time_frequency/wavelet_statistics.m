%% Statistics_Wavelets.m
% Comprehensive stats for Wavelet struct on FCz

clear; clc;
outDir = fullfile('outputs','wavelets');
if ~isfolder(outDir), mkdir(outDir); end

%% -------------------- USER PARAMS --------------------
dataFile = fullfile('data','wavelets','Wavelet_Outside_Visit1.mat');   % <-- change if needed
visit    = 'Visit1';
seg      = 'Seg1';
fcIdx    = 58;              % FCz index

% Conditions
condAll      = {'WG','WNGcorr','SG','SNGerr','SNGcorr'}; % 5th only for post-hoc
condForAnova = {'WG','WNGcorr','SG','SNGerr'};           % 2×2 design

% Map 4 ANOVA conditions to within factors:
% WG       = Supraliminal Go
% WNGcorr  = Supraliminal NoGo
% SG       = Subliminal Go
% SNGerr   = Subliminal NoGo

erpList   = {'N1','P2','N2','P3','L1','L2'};
bandList  = {'Delta','Theta','Alpha1','Alpha2','Beta1','Beta2','Beta3'};

% Pairwise contrasts for post-hoc t-tests
posthocContrasts = {
    'WNGcorr_vs_WG',     'WNGcorr', 'WG';      % Inhibited Supra NoGo > Responded Supra Go
    'SNGerr_vs_SG',      'SNGerr',  'SG';      % Responded Sub NoGo > Responded Sub Go
    'SNGcorr_vs_SG',     'SNGcorr', 'SG';      % Inhibited Sub NoGo > Responded Sub Go
    'SNGcorr_vs_SNGerr', 'SNGcorr', 'SNGerr'}; % Inhibited Sub NoGo > Responded Sub NoGo

%% -------------------- LOAD DATA --------------------
load(dataFile, 'Wavelet');

%% -------------------- SUBJECT LIST --------------------
% Get subject IDs from one representative field
tmpStruct = Wavelet.(visit).(seg).WG.N1.Delta;
allFields = fieldnames(tmpStruct);
subjNames = allFields(startsWith(allFields,'VP'));  % e.g. 'VP006', 'VP007', ...

nSubj = numel(subjNames);
fprintf('Found %d subjects.\n', nSubj);

%% -------------------- RESULT STORAGE --------------------
anovaResults   = {}; % {ERP, Band, Effect, F, DF1, p, N}
posthocResults = {}; % {ERP, Band, Contrast, MeanDiff, T, DF, p, N}

%% -------------------- MAIN LOOPS --------------------
for e = 1:numel(erpList)
    erpName = erpList{e};

    for b = 1:numel(bandList)
        bandName = bandList{b};

        fprintf('Processing ERP=%s, Band=%s\n', erpName, bandName);

        % ============ 1) EXTRACT SUBJECT × CONDITION MEANS ============
        % Data matrix for ANOVA conditions (WG, WNGcorr, SG, SNGerr)
        dataAnova = nan(nSubj, numel(condForAnova));
        % Extra vector for SNGcorr (may have fewer subjects)
        dataSNGcorr = nan(nSubj,1);

        for s = 1:nSubj
            subj = subjNames{s};

            % 4 conditions used in ANOVA
            for c = 1:numel(condForAnova)
                cond = condForAnova{c};
                if isfield(Wavelet.(visit).(seg).(cond).(erpName).(bandName), subj)
                    mat = Wavelet.(visit).(seg).(cond).(erpName).(bandName).(subj);
                    % mat: [68 x nTrials]
                    if ~isempty(mat)
                        vals = mat(fcIdx,:); % FCz
                        dataAnova(s,c) = mean(vals,'omitnan');
                    end
                end
            end

            % SNGcorr (extra condition for post-hoc)
            if isfield(Wavelet.(visit).(seg).SNGcorr.(erpName).(bandName), subj)
                matC = Wavelet.(visit).(seg).SNGcorr.(erpName).(bandName).(subj);
                if ~isempty(matC)
                    valsC = matC(fcIdx,:);
                    dataSNGcorr(s) = mean(valsC,'omitnan');
                end
            end
        end

        % Keep only subjects that have *all four* ANOVA conditions
        validRows = ~any(isnan(dataAnova),2);
        nValid = sum(validRows);

        if nValid < 5
            % too few subjects with complete data
            warning('ERP=%s, Band=%s: too few subjects with complete data, skipping ANOVA.', ...
                     erpName, bandName);
        else
            %% ============ 2) REPEATED-MEASURES ANOVA (2×2) ============
            % Build table for fitrm
            subjFactor = categorical(subjNames(validRows));

            T = table(subjFactor, ...
                      dataAnova(validRows,1), ...
                      dataAnova(validRows,2), ...
                      dataAnova(validRows,3), ...
                      dataAnova(validRows,4), ...
                      'VariableNames', {'Subject','WG','WNGcorr','SG','SNGerr'});

            % Within-design table
            within = table(...
                categorical({'Supra';'Supra';'Sub';'Sub'}), ...
                categorical({'Go';   'NoGo';'Go'; 'NoGo'}), ...
                'VariableNames', {'Condition','Stimulus'});

            % Note: comma-separated list in formula, not dashes!
            rm = fitrm(T, 'WG,WNGcorr,SG,SNGerr ~ 1', 'WithinDesign', within);

            ranovatbl = ranova(rm, 'WithinModel','Condition*Stimulus');

            % Get effect names (row names or WithinModel column)
            if ismember('WithinModel', ranovatbl.Properties.VariableNames)
                termNames = string(ranovatbl.WithinModel);
            else
                termNames = string(ranovatbl.Properties.RowNames);
            end

            % Loop over rows and store non-error effects
            for r = 1:height(ranovatbl)
                term = strtrim(termNames(r));

                % Skip intercept and error rows
                if term == "(Intercept)" || contains(term,"Error") || term == "Residuals"
                    continue;
                end

                % p-value (prefer GG corrected if available)
                if ismember('pValueGG', ranovatbl.Properties.VariableNames)
                    pVal = ranovatbl.pValueGG(r);
                else
                    pVal = ranovatbl.pValue(r);
                end

                % DF (some versions only have DF, not DF2)
                if ismember('DF', ranovatbl.Properties.VariableNames)
                    df1 = ranovatbl.DF(r);
                else
                    df1 = NaN;
                end

                Fval = ranovatbl.F(r);

                anovaResults(end+1,:) = { ...
                    erpName, ...           % ERP
                    bandName, ...          % Band
                    char(term), ...        % Effect (Condition, Stimulus, Condition*Stimulus)
                    Fval, ...              % F
                    df1, ...               % DF1 (within effect)
                    pVal, ...              % p
                    nValid};               % N subjects
            end
        end

        %% ============ 3) POST-HOC PAIRED T-TESTS ============
        % Build per-condition vectors including SNGcorr for all subjects
        condMap = struct();
        condMap.WG      = dataAnova(:,1);
        condMap.WNGcorr = dataAnova(:,2);
        condMap.SG      = dataAnova(:,3);
        condMap.SNGerr  = dataAnova(:,4);
        condMap.SNGcorr = dataSNGcorr;

        for k = 1:size(posthocContrasts,1)
            contrastName = posthocContrasts{k,1};
            condHigh     = posthocContrasts{k,2}; % e.g. WNGcorr
            condLow      = posthocContrasts{k,3}; % e.g. WG

            vHigh = condMap.(condHigh);
            vLow  = condMap.(condLow);

            idx = ~isnan(vHigh) & ~isnan(vLow);
            nPair = sum(idx);

            if nPair < 5
                continue; % too few for this contrast
            end

            [~,p,~,stats] = ttest(vHigh(idx), vLow(idx)); % paired t-test
            meanDiff = mean(vHigh(idx) - vLow(idx), 'omitnan'); % High - Low

            posthocResults(end+1,:) = { ...
                erpName, ...         % ERP
                bandName, ...        % Band
                contrastName, ...    % Contrast
                meanDiff, ...        % Mean difference (High - Low)
                stats.tstat, ...     % T
                stats.df, ...        % DF
                p, ...               % p
                nPair};              % N
        end

    end
end

%% -------------------- SAVE RESULTS --------------------
if ~isempty(anovaResults)
    anovaTable = cell2table(anovaResults, ...
        'VariableNames', {'ERP','Band','Effect','F','DF1','p','N'});
    writetable(anovaTable,fullfile(outDir,'Wavelet_ANOVA_results.csv'));
    fprintf('Saved ANOVA results to Wavelet_ANOVA_results.csv\n');
else
    warning('No ANOVA results were generated.');
end

if ~isempty(posthocResults)
    posthocTable = cell2table(posthocResults, ...
        'VariableNames', {'ERP','Band','Contrast','MeanDiff','T','DF','p','N'});
    writetable(posthocTable,fullfile(outDir,'Wavelet_PostHoc_results.csv'));
    fprintf('Saved post-hoc results to Wavelet_PostHoc_results.csv\n');
else
    warning('No post-hoc results were generated.');
end

fprintf('Done.\n');



%%
%%
%% ================== SUMMARY OF SIGNIFICANT RESULTS ==================

% Make sure result tables exist
if ~exist('anovaTable','var') || ~istable(anovaTable)
    error('anovaTable not found in workspace. Run the ANOVA section first.');
end
if ~exist('posthocTable','var') || ~istable(posthocTable)
    error('posthocTable not found in workspace. Run the post-hoc section first.');
end

% 1) Significant ANOVA effects (p < 0.05)
sigAnovaMask = anovaTable.p < 0.05;
sigAnova     = anovaTable(sigAnovaMask,:);
fprintf('\n=== Significant ANOVA effects (p < 0.05) ===\n');
disp(sigAnova);

% Optionally save
writetable(sigAnova,fullfile(outDir,'Wavelet_ANOVA_sig_only.csv'));

% 2) Significant post-hoc contrasts (p < 0.05)
sigPostMask = posthocTable.p < 0.05;
sigPost     = posthocTable(sigPostMask,:);
fprintf('\n=== Significant Post-hoc contrasts (p < 0.05) ===\n');
disp(sigPost);

% Optionally save
writetable(sigPost,fullfile(outDir,'Wavelet_PostHoc_sig_only.csv'));
