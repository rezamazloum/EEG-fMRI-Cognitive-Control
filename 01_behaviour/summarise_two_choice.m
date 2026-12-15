%% Two-choice discrimination summary (accuracy & RT) — legacy-safe
clear; clc;

dataDir = fullfile('data','two_choice');
outDir = fullfile('outputs','behaviour');
if ~isfolder(outDir), mkdir(outDir); end
outMat  = fullfile(outDir, 'two_choice_discrimination_summary.mat');
outCsv  = fullfile(outDir, 'two_choice_discrimination_summary.csv');

subRange = 6:58;   % VP006 ... VP058

results = []; ri = 0;

for s = subRange
    subid = sprintf('VP%03d', s);
    f = dir(fullfile(dataDir, [subid '*.csv']));
    if isempty(f)
        warning('No CSV found for %s. Skipping.', subid);
        continue
    end
    assert(numel(f)==1,'Multiple input files for %s',subid);
    filePath = fullfile(f(1).folder, f(1).name);

    % ----- READ TABLE (legacy-friendly) -----
    T = [];
    % try tab first
    try
        T = readtable(filePath, 'Delimiter','\t');
    catch
        % very old MATLAB: readtable may ignore Delimiter; try without
        T = readtable(filePath);
    end
    % if came in as one big column, retry with comma
    if width(T) == 1
        try
            T = readtable(filePath, 'Delimiter',',');
        catch
            T = readtable(filePath);
        end
    end

    % lower-case names for safety
    for k = 1:numel(T.Properties.VariableNames)
        T.Properties.VariableNames{k} = lower(T.Properties.VariableNames{k});
    end

    needVars = {'subid','trial','side','response','correct','response_time'};
    missing = setdiff(needVars, T.Properties.VariableNames);
    if ~isempty(missing)
        error('File %s is missing columns: %s', filePath, strjoin(missing, ', '));
    end

    % ----- COERCE TYPES -----
    % trial
    if ~isnumeric(T.trial), T.trial = str2double(cellstr(T.trial)); end
    % correct (0/1)
    if ~isnumeric(T.correct)
        cstr = cellstr(T.correct);
        T.correct = double(strcmpi(cstr,'1') | strcmpi(cstr,'true'));
        nanIdx = isnan(T.correct);
        if any(nanIdx), T.correct(nanIdx) = str2double(cstr(nanIdx)); end
    end
    % response_time
    if ~isnumeric(T.response_time)
        T.response_time = str2double(cellstr(T.response_time));
    end

    % ----- METRICS -----
    acc   = mean(T.correct, 'omitnan');           % accuracy across all trials
    avgRT = mean(T.response_time, 'omitnan');     % mean RT across all trials
    % If you need RT on correct trials only:
    % avgRT = mean(T.response_time(T.correct==1), 'omitnan');

    ri = ri + 1;
    results(ri).subid        = subid;
    results(ri).subject_num  = s;
    results(ri).n_trials     = height(T);
    results(ri).accuracy     = acc;
    results(ri).avg_rt       = avgRT;
end

% ----- SAVE SUMMARY -----
if ~isempty(results)
    summaryTbl = struct2table(results);
else
    summaryTbl = table('Size',[0 5], ...
        'VariableTypes',{'cell','double','double','double','double'}, ...
        'VariableNames',{'subid','subject_num','n_trials','accuracy','avg_rt'});
end

save(outMat, 'summaryTbl');
try
    writetable(summaryTbl, outCsv);
catch
    % very old MATLAB sometimes needs this
    if exist(outCsv,'file'), delete(outCsv); end
    fid = fopen(outCsv,'w');
    fprintf(fid,'subid,subject_num,n_trials,accuracy,avg_rt\n');
    for i=1:height(summaryTbl)
        fprintf(fid,'%s,%d,%d,%.6f,%.6f\n', summaryTbl.subid{i}, summaryTbl.subject_num(i), ...
            summaryTbl.n_trials(i), summaryTbl.accuracy(i), summaryTbl.avg_rt(i));
    end
    fclose(fid);
end

fprintf('Done.\nSaved:\n  %s\n  %s\n', outMat, outCsv);
