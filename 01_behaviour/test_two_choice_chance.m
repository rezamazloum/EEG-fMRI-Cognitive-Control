% Run from repository root after correlate_two_choice.m
load(fullfile('outputs','behaviour','corr_twochoice_vs_GNG.mat'),'twoAcc');
acc = twoAcc;               % your final 50 values
acc = acc(~isnan(acc));         % drop any missing

% Descriptives
n  = numel(acc);
mu = mean(acc);
sd = std(acc, 1);               % population SD (report SD; ttest uses sample SD internally)

% One-sample t-test against chance (0.5)
[h_right,p_right,ci,stats] = ttest(acc, 0.5, 'Tail','right');   % H1: mean > 0.5
% Also report two-tailed p (common in journals)
[~,p_two] = ttest(acc, 0.5, 'Tail','both');

% Effect size (Cohen's d and Hedges' g)
sd_sample = std(acc, 0);                        % sample SD (denominator for d)
d = (mu - 0.5) / sd_sample;
g = d * (1 - 3/(4*n - 9));                      % small-sample unbiased

% Non-parametric confirmation (Wilcoxon signed-rank vs 0.5)
p_signed = signrank(acc, 0.5, 'tail','right');  % H1: median > 0.5

fprintf('Mean = %.3f (%.1f %%)  SD = %.3f (%.1f %%)  n=%d\n', mu, mu*100, sd, sd*100, n);
fprintf('t(%d)=%.2f, p_right=%.4f, p_two=%.4f, 95%%CI=[%.3f, %.3f]\n', ...
        stats.df, stats.tstat, p_right, p_two, ci(1), ci(2));
fprintf('Effect sizes: d=%.2f, g=%.2f; Wilcoxon p=%.4f\n', d, g, p_signed);
