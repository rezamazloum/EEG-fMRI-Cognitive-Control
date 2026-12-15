%% ============================================================
% Visit1 Reaction Time Extraction
%
% Conditions:
%   CTcorr  -> Responded_Catch
%   SG      -> Responded_Subliminal_Go
%   SNGerr  -> Responded_Subliminal_NoGo
%   WG      -> Responded_Supraliminal_Go
%   WNGerr  -> Responded_Supraliminal_NoGo
%
% For each subject and condition:
%   - read ONE .vmrk file only
%   - identify exact stimulus marker
%   - identify S129 response marker
%   - pair each stimulus with first S129 before next stimulus
%   - compute RT in ms
%   - retain 0 < RT < 1000 ms
%
% Outputs:
%   Trial-level CSV/MAT
%   Subject-summary CSV/MAT
%   Wide-format subject mean RT CSV
%
% ============================================================

clc;
clear;
close all;


%% ============================================================
% 1. PATHS
% ============================================================

rootFolder = ...
    fullfile('data','markers');

outputFolder = ...
    fullfile('outputs','behaviour');

if ~exist(outputFolder, 'dir')
    mkdir(outputFolder);
end


%% ============================================================
% 2. SETTINGS
% ============================================================

visit   = 'Visit1';
segment = 'Seg1';

SAMPLING_RATE = 256;   % Hz

MIN_RT_MS = 0;
MAX_RT_MS = 1000;

LOW_TRIAL_THRESHOLD = 5;


%% ============================================================
% 3. CONDITIONS
% ============================================================

conditionFolders = { ...
    'CTcorr', ...
    'SG', ...
    'SNGerr', ...
    'WG', ...
    'WNGerr'};

stimulusMarkers = { ...
    'Ct', ...
    'SG', ...
    'SNG', ...
    'WG', ...
    'WNG'};

conditionNames = { ...
    'Responded_Catch', ...
    'Responded_Subliminal_Go', ...
    'Responded_Subliminal_NoGo', ...
    'Responded_Supraliminal_Go', ...
    'Responded_Supraliminal_NoGo'};


%% ============================================================
% 4. PARTICIPANT GROUPS
% ============================================================

groups = readtable(fullfile('data','participant_groups.csv'),'TextType','string');
group_rAIC = cellstr(groups.SubjectID(groups.Group == "rAIC"));
group_V1 = cellstr(groups.SubjectID(groups.Group == "V1"));


%% ============================================================
% 5. INITIALIZE OUTPUT TABLE
% ============================================================

AllRT = table( ...
    strings(0,1), ...
    strings(0,1), ...
    strings(0,1), ...
    zeros(0,1), ...
    zeros(0,1), ...
    'VariableNames', { ...
        'SubjectID', ...
        'Group', ...
        'Condition', ...
        'Trial', ...
        'ReactionTime_ms'} ...
    );

ReactionTime = struct;


%% ============================================================
% 6. MAIN LOOP OVER CONDITIONS
% ============================================================

for c = 1:numel(conditionFolders)

    sourceFolder    = conditionFolders{c};
    stimulusMarker  = stimulusMarkers{c};
    conditionName   = conditionNames{c};

    conditionPath = fullfile( ...
        rootFolder, ...
        visit, ...
        segment, ...
        sourceFolder);

    fprintf('\n=================================================\n');
    fprintf('Condition: %s\n', conditionName);
    fprintf('Marker:    %s\n', stimulusMarker);
    fprintf('=================================================\n');


    if ~isfolder(conditionPath)
        warning('Condition folder not found: %s', conditionPath);
        continue;
    end


    %% --------------------------------------------------------
    % Find subject folders
    % ---------------------------------------------------------

    subjectDirs = dir(fullfile(conditionPath, 'VP*'));
    subjectDirs = subjectDirs([subjectDirs.isdir]);


    for s = 1:numel(subjectDirs)

        subjectID = subjectDirs(s).name;


        %% ----------------------------------------------------
        % Determine group
        % -----------------------------------------------------

        if ismember(subjectID, group_rAIC)

            groupName = 'rAIC';

        elseif ismember(subjectID, group_V1)

            groupName = 'V1';

        else

            fprintf('Skipping unlisted participant: %s\n', subjectID);
            continue;

        end


        subjectPath = fullfile(conditionPath, subjectID);


        %% ----------------------------------------------------
        % Find .vmrk files
        % -----------------------------------------------------

        vmrkFiles = dir(fullfile(subjectPath, '*.vmrk'));

        if isempty(vmrkFiles)

            warning( ...
                'No .vmrk file found: %s | %s', ...
                subjectID, conditionName);

            continue;

        end


        %% ----------------------------------------------------
        % Sort and use ONLY first .vmrk
        %
        % Important:
        % Multiple derived .vmrk files may contain duplicated
        % trials from the same original EEG segmentation.
        % -----------------------------------------------------

        [~, sortIdx] = sort({vmrkFiles.name});
        vmrkFiles = vmrkFiles(sortIdx);

        vmrkFile = fullfile( ...
            vmrkFiles(1).folder, ...
            vmrkFiles(1).name);


        fprintf( ...
            '%s | %s | using: %s\n', ...
            subjectID, ...
            conditionName, ...
            vmrkFiles(1).name);


        if numel(vmrkFiles) > 1

            fprintf( ...
                '   Note: %d .vmrk files found; first file only used.\n', ...
                numel(vmrkFiles));

        end


        %% ====================================================
        % 7. READ AND PARSE VMRK FILE
        % =====================================================

        fid = fopen(vmrkFile, 'r');

        if fid == -1

            warning('Could not open file: %s', vmrkFile);
            continue;

        end


        markerType        = strings(0,1);
        markerDescription = strings(0,1);
        markerPosition    = zeros(0,1);


        while ~feof(fid)

            line = fgetl(fid);

            if ~ischar(line)
                continue;
            end


            %% Only marker lines such as:
            % Mk2=Stimulus,WG,52,1,0
            % Mk5=Stimulus,S129,156,1,0

            if isempty(regexp(line, '^Mk\d+=', 'once'))
                continue;
            end


            equalPos = strfind(line, '=');

            if isempty(equalPos)
                continue;
            end


            markerString = line(equalPos(1)+1:end);

            parts = strsplit(markerString, ',');


            if numel(parts) < 3
                continue;
            end


            currentType = strtrim(parts{1});

            currentDescription = strtrim(parts{2});

            currentPosition = ...
                str2double(strtrim(parts{3}));


            if isnan(currentPosition)
                continue;
            end


            markerType(end+1,1) = ...
                string(currentType);

            markerDescription(end+1,1) = ...
                string(currentDescription);

            markerPosition(end+1,1) = ...
                currentPosition;

        end

        fclose(fid);


        %% ====================================================
        % 8. FIND EXACT STIMULUS AND RESPONSE MARKERS
        % =====================================================

        stimulusIdx = ...
            markerType == "Stimulus" & ...
            strcmpi( ...
                strtrim(markerDescription), ...
                stimulusMarker);


        responseIdx = ...
            markerType == "Stimulus" & ...
            strcmpi( ...
                strtrim(markerDescription), ...
                'S129');


        stimulusPositions = ...
            markerPosition(stimulusIdx);

        responsePositions = ...
            markerPosition(responseIdx);


        fprintf( ...
            '   Stimulus markers: %d | Response markers: %d\n', ...
            numel(stimulusPositions), ...
            numel(responsePositions));


        if isempty(stimulusPositions)

            warning( ...
                'No exact %s stimulus markers found for %s.', ...
                stimulusMarker, subjectID);

            continue;

        end


        %% ====================================================
        % 9. COMPUTE REACTION TIMES
        % =====================================================

        subjectRT = [];


        for t = 1:numel(stimulusPositions)

            stimPos = stimulusPositions(t);


            %% Next stimulus defines the next trial

            if t < numel(stimulusPositions)

                nextStimPos = ...
                    stimulusPositions(t+1);

            else

                nextStimPos = Inf;

            end


            %% Find responses after current stimulus
            % and before next stimulus

            candidateResponses = ...
                responsePositions( ...
                    responsePositions > stimPos & ...
                    responsePositions < nextStimPos);


            %% No response = not a responded trial

            if isempty(candidateResponses)
                continue;
            end


            %% Use first response after stimulus

            responsePos = candidateResponses(1);


            %% RT in samples

            RT_samples = ...
                responsePos - stimPos;


            %% Convert samples to milliseconds

            RT_ms = ...
                RT_samples * ...
                1000 / SAMPLING_RATE;


            %% Keep plausible RTs

            if RT_ms > MIN_RT_MS && ...
               RT_ms < MAX_RT_MS

                subjectRT(end+1,1) = ...
                    RT_ms; %#ok<SAGROW>

            end

        end


        %% ====================================================
        % 10. STORE SUBJECT RT
        % =====================================================

        nTrials = numel(subjectRT);

        fprintf( ...
            '   Valid responded trials: %d\n', ...
            nTrials);


        ReactionTime. ...
            (groupName). ...
            (subjectID). ...
            (conditionName) = ...
            subjectRT;


        %% ----------------------------------------------------
        % Add trial-level data to master table
        % -----------------------------------------------------

        if nTrials > 0

            tempTable = table( ...
                repmat( ...
                    string(subjectID), ...
                    nTrials, 1), ...
                repmat( ...
                    string(groupName), ...
                    nTrials, 1), ...
                repmat( ...
                    string(conditionName), ...
                    nTrials, 1), ...
                (1:nTrials)', ...
                subjectRT, ...
                'VariableNames', { ...
                    'SubjectID', ...
                    'Group', ...
                    'Condition', ...
                    'Trial', ...
                    'ReactionTime_ms'} ...
                );


            AllRT = [AllRT; tempTable]; %#ok<AGROW>

        end

    end
end


%% ============================================================
% 11. DISPLAY TOTAL TRIAL COUNTS
% ============================================================

fprintf('\n=================================================\n');
fprintf('TOTAL VALID RESPONDED TRIAL COUNTS\n');
fprintf('=================================================\n');


trialCounts = groupsummary( ...
    AllRT, ...
    'Condition');

disp(trialCounts);


%% ============================================================
% 12. SUBJECT-LEVEL SUMMARY
% ============================================================

SubjectSummary = groupsummary( ...
    AllRT, ...
    {'SubjectID','Group','Condition'}, ...
    {'mean','median','std'}, ...
    'ReactionTime_ms');


%% ============================================================
% 13. RENAME SUMMARY VARIABLES SAFELY
% ============================================================

varNames = SubjectSummary.Properties.VariableNames;


%% GroupCount -> NumberOfTrials

idx = find( ...
    strcmp(varNames, 'GroupCount'), ...
    1);

if ~isempty(idx)

    SubjectSummary.Properties.VariableNames{idx} = ...
        'NumberOfTrials';

end


%% Refresh names

varNames = ...
    SubjectSummary.Properties.VariableNames;


%% mean_ReactionTime_ms -> MeanReactionTime_ms

idx = find( ...
    strcmp(varNames, ...
    'mean_ReactionTime_ms'), ...
    1);

if ~isempty(idx)

    SubjectSummary.Properties.VariableNames{idx} = ...
        'MeanReactionTime_ms';

end


%% Refresh names

varNames = ...
    SubjectSummary.Properties.VariableNames;


%% median_ReactionTime_ms -> MedianReactionTime_ms

idx = find( ...
    strcmp(varNames, ...
    'median_ReactionTime_ms'), ...
    1);

if ~isempty(idx)

    SubjectSummary.Properties.VariableNames{idx} = ...
        'MedianReactionTime_ms';

end


%% Refresh names

varNames = ...
    SubjectSummary.Properties.VariableNames;


%% std_ReactionTime_ms -> SDReactionTime_ms

idx = find( ...
    strcmp(varNames, ...
    'std_ReactionTime_ms'), ...
    1);

if ~isempty(idx)

    SubjectSummary.Properties.VariableNames{idx} = ...
        'SDReactionTime_ms';

end


%% ============================================================
% 14. FIX SD FOR SINGLE-TRIAL CONDITIONS
% ============================================================

if ismember( ...
        'SDReactionTime_ms', ...
        SubjectSummary.Properties.VariableNames)

    idx_singleTrial = ...
        SubjectSummary.NumberOfTrials < 2;

    if any(idx_singleTrial)

        SubjectSummary.SDReactionTime_ms( ...
            idx_singleTrial) = NaN;

    end

end


%% ============================================================
% 15. LOW-TRIAL-COUNT FLAGS
% ============================================================

SubjectSummary.LowTrialCount = ...
    SubjectSummary.NumberOfTrials < ...
    LOW_TRIAL_THRESHOLD;


%% Initialize quality label

SubjectSummary.TrialCountFlag = ...
    repmat( ...
        "OK", ...
        height(SubjectSummary), ...
        1);


%% Fewer than 5 trials

idx_low = ...
    SubjectSummary.NumberOfTrials < ...
    LOW_TRIAL_THRESHOLD;

if any(idx_low)

    SubjectSummary.TrialCountFlag(idx_low) = ...
        "Low";

end


%% Single-trial cases

idx_single = ...
    SubjectSummary.NumberOfTrials < 2;

if any(idx_single)

    SubjectSummary.TrialCountFlag(idx_single) = ...
        "Single trial";

end


%% ============================================================
% 16. DISPLAY LOW-TRIAL CONDITIONS
% ============================================================

fprintf('\n=================================================\n');
fprintf('LOW-TRIAL-COUNT SUBJECT / CONDITION PAIRS\n');
fprintf('Threshold: fewer than %d trials\n', ...
    LOW_TRIAL_THRESHOLD);
fprintf('=================================================\n');


LowTrialTable = ...
    SubjectSummary( ...
        SubjectSummary.LowTrialCount, :);


if isempty(LowTrialTable)

    fprintf( ...
        'No subject-condition pair had fewer than %d trials.\n', ...
        LOW_TRIAL_THRESHOLD);

else

    disp( ...
        LowTrialTable(:, { ...
            'SubjectID', ...
            'Group', ...
            'Condition', ...
            'NumberOfTrials', ...
            'MeanReactionTime_ms', ...
            'MedianReactionTime_ms', ...
            'SDReactionTime_ms', ...
            'TrialCountFlag'}));

end


%% ============================================================
% 17. CREATE WIDE SUBJECT-MEAN TABLE
% ============================================================

MeanTable = ...
    SubjectSummary(:, { ...
        'SubjectID', ...
        'Group', ...
        'Condition', ...
        'MeanReactionTime_ms'});


SubjectMeanWide = unstack( ...
    MeanTable, ...
    'MeanReactionTime_ms', ...
    'Condition');


%% ============================================================
% 18. SPLIT BY GROUP
% ============================================================

RT_rAIC = ...
    AllRT(AllRT.Group == "rAIC", :);

RT_V1 = ...
    AllRT(AllRT.Group == "V1", :);


Summary_rAIC = ...
    SubjectSummary( ...
        SubjectSummary.Group == "rAIC", :);

Summary_V1 = ...
    SubjectSummary( ...
        SubjectSummary.Group == "V1", :);


MeanWide_rAIC = ...
    SubjectMeanWide( ...
        SubjectMeanWide.Group == "rAIC", :);

MeanWide_V1 = ...
    SubjectMeanWide( ...
        SubjectMeanWide.Group == "V1", :);


%% ============================================================
% 19. SAVE TRIAL-LEVEL CSV FILES
% ============================================================

writetable( ...
    RT_rAIC, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_rAIC_TrialLevel.csv'));


writetable( ...
    RT_V1, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_V1_TrialLevel.csv'));


writetable( ...
    AllRT, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_AllSubjects_TrialLevel.csv'));


%% ============================================================
% 20. SAVE SUBJECT-SUMMARY CSV FILES
% ============================================================

writetable( ...
    Summary_rAIC, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_rAIC_SubjectSummary.csv'));


writetable( ...
    Summary_V1, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_V1_SubjectSummary.csv'));


writetable( ...
    SubjectSummary, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_AllSubjects_SubjectSummary_Long.csv'));


%% ============================================================
% 21. SAVE WIDE SUBJECT-MEAN CSV FILES
% ============================================================

writetable( ...
    MeanWide_rAIC, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_rAIC_SubjectMeans.csv'));


writetable( ...
    MeanWide_V1, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_V1_SubjectMeans.csv'));


writetable( ...
    SubjectMeanWide, ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_AllSubjects_SubjectMeans.csv'));


%% ============================================================
% 22. SAVE MAT FILES
% ============================================================

save( ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_rAIC.mat'), ...
    'RT_rAIC', ...
    'Summary_rAIC', ...
    'MeanWide_rAIC');


save( ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_V1.mat'), ...
    'RT_V1', ...
    'Summary_V1', ...
    'MeanWide_V1');


save( ...
    fullfile( ...
        outputFolder, ...
        'ReactionTime_Visit1_AllSubjects.mat'), ...
    'AllRT', ...
    'SubjectSummary', ...
    'SubjectMeanWide', ...
    'ReactionTime');


%% ============================================================
% 23. FINAL SUBJECT CHECK
% ============================================================

subjectsExtracted = ...
    unique(AllRT.SubjectID);


fprintf('\n=================================================\n');
fprintf('FINAL SUMMARY\n');
fprintf('=================================================\n');


fprintf( ...
    'Unique participants extracted: %d\n', ...
    numel(subjectsExtracted));


fprintf('\nSubjects:\n');

disp(subjectsExtracted);


fprintf('\nOutput folder:\n%s\n', ...
    outputFolder);


fprintf('\nSubject summary preview:\n');

disp( ...
    SubjectSummary( ...
        1:min(20,height(SubjectSummary)), :));


disp('Reaction-time extraction completed successfully.');
