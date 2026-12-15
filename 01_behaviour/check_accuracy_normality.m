%% Check normality of Accuracy data (50 x 7)

clear; clc; close all;

%% Load file
dataStruct = load(fullfile('data','behaviour','Accuracy.mat'));
varNames = fieldnames(dataStruct);
Accuracy = dataStruct.(varNames{1});   % assumes first variable is the matrix

[nSubj, nCond] = size(Accuracy);

fprintf('Loaded Accuracy matrix: %d subjects x %d conditions\n\n', nSubj, nCond);

%% Loop through conditions
for c = 1:nCond
    
    x = Accuracy(:, c);
    
    fprintf('Condition %d:\n', c);
    
    % Remove NaNs if any
    x = x(~isnan(x));
    
    % --- Lilliefors normality test (always available)
    [h_lillie, p_lillie] = lillietest(x);
    fprintf('  Lilliefors test: p = %.4f | Normal? %s\n', ...
        p_lillie, string(~h_lillie));
    
    % --- Try Shapiro-Wilk if available
    if exist('swtest','file') == 2
        [h_sw, p_sw] = swtest(x);
        fprintf('  Shapiro-Wilk:  p = %.4f | Normal? %s\n', ...
            p_sw, string(~h_sw));
    end
    
    % --- Skewness and Kurtosis
    fprintf('  Skewness: %.3f\n', skewness(x));
    fprintf('  Kurtosis: %.3f\n\n', kurtosis(x));
    
    %% Plot histogram + QQ plot
    figure('Name', sprintf('Condition %d', c), 'Color', 'w');
    
    subplot(1,2,1)
    histogram(x, 'Normalization', 'pdf')
    hold on
    mu = mean(x);
    sigma = std(x);
    xx = linspace(min(x), max(x), 100);
    plot(xx, normpdf(xx, mu, sigma), 'r', 'LineWidth', 2)
    title(sprintf('Histogram (Cond %d)', c))
    
    subplot(1,2,2)
    qqplot(x)
    title(sprintf('Q-Q Plot (Cond %d)', c))
end
