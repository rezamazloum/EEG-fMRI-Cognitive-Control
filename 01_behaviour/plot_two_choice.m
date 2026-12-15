%% Two-choice task: within- and across-subject visualizations


% -------- INPUTS --------
% Put your final 50 accuracies here (proportions 0..1). NaNs allowed; they’ll be ignored.
load(fullfile('outputs','behaviour','corr_twochoice_vs_GNG.mat'),'twoAcc');
acc = twoAcc;

% Task/trials info for within-subject (binomial)
nTrials = 80;          % trials per subject
p0 = 0.5;             % chance
alpha = 0.05;         % one-tailed (H1: above chance)

% -------- DERIVED --------
acc = acc(:);                          % force column
acc = acc(~isnan(acc));                % drop missing if any
N = numel(acc);

% Binomial critical threshold for within-subject “above chance”
critK = binoinv(1-alpha, nTrials, p0) + 1; % exact upper-tail threshold  % minimal #correct to be significant
critProp = critK / nTrials;             % proportion for exact threshold

% Across-subject descriptives (all)
mu_all = mean(acc);
sd_all = std(acc, 1);                   % SD for reporting (population formula)

% Across-subject descriptives (exclude individually above-chance)
acc_sub = acc(acc < critProp);          % exclude >= critProp
mu_sub = mean(acc_sub);
sd_sub = std(acc_sub, 1);

% -------- SETTINGS FOR PLOTS --------
edges = 0.35:0.0125:0.70;  % bin edges at 1/80 resolution (0.0125) from 35%..70%
grey  = [0.35 0.35 0.35];
chanceColor = [0.20 0.47 0.75];
critColor   = [0.80 0.15 0.15];
meanColor   = [0.10 0.55 0.10];

% -------- FIGURE 1: Across-subjects (ALL subjects) --------
figure('Color','w','Position',[100 100 900 420]);
tiledlayout(1,2, 'Padding','compact', 'TileSpacing','compact');

% (a) All subjects
nexttile;
h1 = histogram(acc, edges, 'FaceColor',[0.7 0.7 0.8], 'EdgeColor','w');
% After you create each axes (right after histogram/bar and before xlines):
ax = gca;                          % current axes
set(ax, 'FontSize', 14, ...        % tick labels size
        'FontWeight', 'bold', ...  % tick labels weight
        'LineWidth', 1.5);         % axis box/ticks thickness

xlabel('Accuracy (proportion)', 'FontSize', 16, 'FontWeight', 'bold');
ylabel('Number of subjects',     'FontSize', 16, 'FontWeight', 'bold');


hold on;
%xline(0.50, '--', '50% chance', 'LineWidth',1.5, 'Color', chanceColor, 'LabelHorizontalAlignment','left');
%xline(critProp, '-', sprintf('%.1f%% binomial threshold', critProp*100), ...
%    'LineWidth',1.8, 'Color', critColor, 'LabelHorizontalAlignment','left');
%xline(mu_all, '-', sprintf('Mean = %.1f%%', mu_all*100), 'LineWidth',1.8, 'Color', meanColor, 'LabelHorizontalAlignment','left');

xline(0.50, '--', 'LineWidth',1.5, 'Color', chanceColor, 'LabelHorizontalAlignment','left');
xline(critProp, '-', ...
    'LineWidth',1.8, 'Color', critColor, 'LabelHorizontalAlignment','left');
xline(mu_all, '-', 'LineWidth',1.8, 'Color', meanColor, 'LabelHorizontalAlignment','left');


hold off;
xlabel('Accuracy (proportion)'); ylabel('Number of subjects');
title(sprintf('All subjects (n=%d): Mean=%.1f%%, SD=%.1f%%', N, mu_all*100, sd_all*100));
xlim([edges(1) edges(end)]);
box off; set(gca,'LineWidth',1.2,'FontSize',11);

% (b) Excluding individually above-chance (>= threshold)
nexttile;
h2 = histogram(acc_sub, edges, 'FaceColor',[0.8 0.7 0.7], 'EdgeColor','w');
% After you create each axes (right after histogram/bar and before xlines):
ax = gca;                          % current axes
set(ax, 'FontSize', 14, ...        % tick labels size
        'FontWeight', 'bold', ...  % tick labels weight
        'LineWidth', 1.5);         % axis box/ticks thickness

xlabel('Accuracy (proportion)', 'FontSize', 16, 'FontWeight', 'bold');
ylabel('Number of subjects',     'FontSize', 16, 'FontWeight', 'bold');


hold on;
%xline(0.50, '--', '50% chance', 'LineWidth',1.5, 'Color', chanceColor, 'LabelHorizontalAlignment','left');
%xline(critProp, '-', sprintf('%.1f%% threshold', critProp*100), 'LineWidth',1.2, 'Color', critColor, 'LabelHorizontalAlignment','left');

xline(0.50, '--', 'LineWidth',1.5, 'Color', chanceColor, 'LabelHorizontalAlignment','left');
xline(critProp, '-', 'LineWidth',1.2, 'Color', critColor, 'LabelHorizontalAlignment','left');


if ~isnan(mu_sub)
    %xline(mu_sub, '-', sprintf('Mean = %.1f%%', mu_sub*100), 'LineWidth',1.8, 'Color', meanColor, 'LabelHorizontalAlignment','left');
    xline(mu_sub, '-', 'LineWidth',1.8, 'Color', meanColor, 'LabelHorizontalAlignment','left');
end
hold off;
xlabel('Accuracy (proportion)'); ylabel('Number of subjects');
title(sprintf('Exclude ≥ %.1f%%%% (n=%d): Mean=%.1f%%, SD=%.1f%%', critProp*100, numel(acc_sub), mu_sub*100, sd_sub*100));
xlim([edges(1) edges(end)]);
box off; set(gca,'LineWidth',1.2,'FontSize',11);

sgtitle('Across-subjects distributions of two-choice accuracy','FontWeight','bold');

% Optional: save
exportgraphics(gcf, fullfile('outputs','behaviour','AcrossSubjects_histograms.png'), 'Resolution',300);

% -------- FIGURE 2: Within-subjects binomial null (n=80, p=0.5) --------
% Plot the exact binomial null distribution in PROPORTION units, shade critical region
k = 0:nTrials;
xProp = k / nTrials;
pmf = binopdf(k, nTrials, p0);

figure('Color','w','Position',[120 120 820 420]);
bar(xProp, pmf, 1, 'FaceColor',[0.85 0.85 0.90], 'EdgeColor','w'); % full null

% After you create each axes (right after histogram/bar and before xlines):
ax = gca;                          % current axes
set(ax, 'FontSize', 14, ...        % tick labels size
        'FontWeight', 'bold', ...  % tick labels weight
        'LineWidth', 1.5);         % axis box/ticks thickness

xlabel('Accuracy (proportion)', 'FontSize', 16, 'FontWeight', 'bold');
ylabel('Number of subjects',     'FontSize', 16, 'FontWeight', 'bold');



hold on;
% Shade the critical region k >= critK
maskCrit = k >= critK;
bar(xProp(maskCrit), pmf(maskCrit), 1, 'FaceColor',[1.0 0.82 0.82], 'EdgeColor','w');
% Reference lines

%xline(0.50, '--', '50% chance', 'Color', chanceColor, 'LineWidth',1.5, 'LabelHorizontalAlignment','left');
%xline(critProp, '-', sprintf('%.1f%% threshold (k \\ge %d of %d)', critProp*100, critK, nTrials), ...
%    'Color', critColor, 'LineWidth',1.8, 'LabelHorizontalAlignment','left');

xline(0.50, '--', 'Color', chanceColor, 'LineWidth',1.5, 'LabelHorizontalAlignment','left');
xline(critProp, '-', ...
    'Color', critColor, 'LineWidth',1.8, 'LabelHorizontalAlignment','left');



xlabel('Proportion correct (per subject)');
ylabel('Probability under Binomial(n=80, p=0.5)');
title('Within-subject chance model (exact binomial) with critical region');
xlim([min(xProp) max(xProp)]);
box off; set(gca,'LineWidth',1.2,'FontSize',11);
exportgraphics(gcf, fullfile('outputs','behaviour','WithinSubject_binomial_null.png'), 'Resolution',300);

% -------- OPTIONAL: small legend preview in Figure 1 left axis --------
% You can add a legend if you like; kept off for a cleaner journal style.
