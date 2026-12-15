outDir = fullfile('outputs','wavelets');
posthocTable = readtable(fullfile(outDir,'Wavelet_PostHoc_results.csv'));
erpList = {'N1','P2','N2','P3','L1','L2'};
bandList = {'Delta','Theta','Alpha1','Alpha2','Beta1','Beta2','Beta3'};
%% ================== HEATMAPS: POST-HOC RESULTS =======================
% Visualize signed significance-weighted effect size for each contrast
% Heatmap value = MeanDiff * ( -log10(p) ), masked for p >= 0.05
% ERP components on x-axis, frequency bands on y-axis

if ~exist('posthocTable','var') || ~istable(posthocTable)
    error('posthocTable not found. Run post-hoc first.');
end

contrastsOfInterest = {'WNGcorr_vs_WG','SNGerr_vs_SG','SNGcorr_vs_SG','SNGcorr_vs_SNGerr'};

pThresh = 0.05;

for c = 1:numel(contrastsOfInterest)
    cname = contrastsOfInterest{c};
    
    % Matrix: rows = Bands, cols = ERP (for desired axis orientation)
    nBand = numel(bandList);
    nERP  = numel(erpList);
    pMat  = nan(nBand, nERP);
    mdMat = nan(nBand, nERP);   % Mean differences
    
    for bIdx = 1:nBand
        for eIdx = 1:nERP
            mask = strcmp(posthocTable.ERP,      erpList{eIdx}) & ...
                   strcmp(posthocTable.Band,     bandList{bIdx}) & ...
                   strcmp(posthocTable.Contrast, cname);
            if any(mask)
                pVal = posthocTable.p(mask);
                md   = posthocTable.MeanDiff(mask);
                pMat(bIdx,eIdx)  = pVal(1);
                mdMat(bIdx,eIdx) = md(1);
            end
        end
    end
    
    % Avoid log10(0)
    pMat(pMat < realmin) = realmin;
    
    % Signed significance-weighted effect:
    % value = MeanDiff * (-log10(p))
    valMat = -log10(pMat) .* mdMat;
    
    % Mask non-significant or missing
    valMat(pMat >= pThresh | isnan(pMat) | isnan(mdMat)) = NaN;
    
    % Plot
    figure('Name',['Post-hoc heatmap: ' cname],'Color','w');
    imagesc(valMat,'AlphaData',isfinite(valMat));
    set(gca,'Color',[0.9 0.9 0.9]);
    colormap(gca, [linspace(0,1,128)' linspace(0,1,128)' ones(128,1); ones(128,1) linspace(1,0,128)' linspace(1,0,128)']);
    cb = colorbar;
    ylabel(cb, 'MeanDiff × -log10(p)', 'FontSize', 12, 'FontWeight', 'bold');
    set(cb, 'FontSize', 12, 'FontWeight', 'bold');
    
    % Safe symmetric caxis around zero
    finiteVals = valMat(~isnan(valMat));
    if ~isempty(finiteVals) && max(abs(finiteVals))>0
        cmax = max(abs(finiteVals));
        caxis([-cmax cmax]);
    else
        cmax = 1;
        caxis([-1 1]);
    end
    
    set(gca, ...
        'XTick', 1:nERP, ...
        'XTickLabel', erpList, ...
        'YTick', 1:nBand, ...
        'YTickLabel', bandList, ...
        'YDir', 'normal', ...
        'FontSize', 12, ...
        'FontWeight', 'bold');
    xlabel('ERP component', 'FontSize', 14, 'FontWeight', 'bold');
    ylabel('Frequency band', 'FontSize', 14, 'FontWeight', 'bold');
    title(sprintf('Post-hoc contrast: %s (colored = sig. signed effect)', ...
          strrep(cname,'_','\_')), ...
          'FontSize', 16, 'FontWeight', 'bold');
    
    % ===== Add MeanDiff annotations in significant cells =====
    hold on;
    for bIdx = 1:nBand
        for eIdx = 1:nERP
            if ~isnan(valMat(bIdx,eIdx))
                md = mdMat(bIdx,eIdx);
                txt = sprintf('%.2f', md);
                
                % Choose text color depending on background intensity
                if abs(valMat(bIdx,eIdx)) > 0.5 * cmax
                    txtColor = 'w';
                else
                    txtColor = 'k';
                end
                
                text(eIdx, bIdx, txt, ...
                    'HorizontalAlignment', 'center', ...
                    'VerticalAlignment',   'middle', ...
                    'FontSize', 10, ...
                    'FontWeight', 'bold', ...
                    'Color', txtColor);
            end
        end
    end
    hold off;
    exportgraphics(gcf,fullfile(outDir,[cname '.png']),'Resolution',300);
end
