% Historical analysis; read VALIDATION.md before enabling.
error('Review required: verify analysis choices and remove this guard locally.');

%-----------------------------------------------------------------------
% Job saved on 07-Apr-2021 13:37:57 by cfg_util (rev $Rev: 7345 $)
% spm SPM - SPM12 (7771)
% cfg_basicio BasicIO - Unknown
%-----------------------------------------------------------------------
load ('data\MAT_Data\Wavelet_Inside.mat');
subjects = table2cell(readtable('data\subjects_name_V1.xlsx'));

Interval = {'N1'};
%frequencies = {'Delta','Theta','Beta1','Beta2','Beta3'};
frequencies = {'Beta1','Beta2'};

for interv=1:length(Interval)
    Inter = Interval{interv};
    
    
        
    
for f =1:length(frequencies)
frequenc = frequencies{f};

if interv==1&&f==2
        Roi = 10;
    elseif interv==1&&f==5
        Roi = 18;
    elseif interv==1&&f==6
        Roi = 18;
    elseif interv==1&&f==7
        Roi = 4;
    elseif interv==2&&f==1
        Roi = 11;
    elseif interv==2&&f==5
        Roi = 18;
    elseif interv==2&&f==6
        Roi = 37;
    elseif interv==2&&f==7
        Roi = 37;
        
        
        
    elseif interv==3&&f==1
        Roi = 11;
    elseif interv==3&&f==2
        Roi = 34;
    elseif interv==3&&f==4
        Roi = 35;
    elseif interv==3&&f==5
        Roi = 18;
    elseif interv==3&&f==6
        Roi = 18;
    elseif interv==3&&f==7
        Roi = 18;
    
        
     elseif interv==4&&f==2
        Roi = 34;
    elseif interv==4&&f==4
        Roi = 46;
    elseif interv==4&&f==5
        Roi = 18;
    elseif interv==4&&f==6
        Roi = 37;
    elseif interv==4&&f==7
        Roi = 37;

        
     elseif interv==5&&f==2
        Roi = 34;
    elseif interv==5&&f==3
        Roi = 34;
    elseif interv==5&&f==4
        Roi = 20;
    elseif interv==5&&f==5
        Roi = 36;
    elseif interv==5&&f==6
        Roi = 37;
    elseif interv==5&&f==7
        Roi = 37;
        
        
    elseif interv==6&&f==2
        Roi = 34;
    elseif interv==6&&f==3
        Roi = 56;
    elseif interv==6&&f==4
        Roi = 34;
    elseif interv==6&&f==5
        Roi = 37;
    elseif interv==6&&f==6
        Roi = 37;
    elseif interv==6&&f==7
        Roi = 7;
        
        
        
        
    else
        Roi = 18;
end


for i = 1:length(subjects)
            sub = subjects{i};
            
            % Check if the required files exist
            onset_file_1 = ['data/fmri/sub-' sub '/ses-01/onsets_SBrun1.mat'];
            onset_file_2 = ['data/fmri/sub-' sub '/ses-01/onsets_SBrun2.mat'];

            if exist(onset_file_1, 'file')
                
                
            

            % Load the onsets
            onset_1 = load(onset_file_1);
            onset_2 = load(onset_file_2);
    


reg_run1 = {['data/fmri/sub-' sub '/ses-01/rp_asub-' sub '_ses-01_task-Gonogo_acq-singleband_run-1_bold.txt']};
reg_run2 = {['data/fmri/sub-' sub '/ses-01/rp_asub-' sub '_ses-01_task-Gonogo_acq-singleband_run-2_bold.txt']};

parameters_1 = Wavelet.Visit1.Seg1.WG.(Inter).(frequenc).(sub);
parameters_2 = Wavelet.Visit1.Seg1.WNGcorr.(Inter).(frequenc).(sub);
parameters_3 = Wavelet.Visit1.Seg2.WG.(Inter).(frequenc).(sub);
parameters_4 = Wavelet.Visit1.Seg2.WNGcorr.(Inter).(frequenc).(sub);
parameters_5 = Wavelet.Visit1.Seg1.SG.(Inter).(frequenc).(sub);
parameters_6 = Wavelet.Visit1.Seg1.SNGerr.(Inter).(frequenc).(sub);
parameters_7 = Wavelet.Visit1.Seg2.SG.(Inter).(frequenc).(sub);
parameters_8 = Wavelet.Visit1.Seg2.SNGerr.(Inter).(frequenc).(sub);

if length(onset_1.onsets{1})> size(parameters_1,2)
    parameters_1 = [parameters_1 repmat(mean(parameters_1,2),1,((length(onset_1.onsets{1}))-size(parameters_1,2)))];
elseif length(onset_1.onsets{1})< size(parameters_1,2)
    parameters_1 = parameters_1(:,1:length(onset_1.onsets{1}));
end

if length(onset_1.onsets{2})> size(parameters_2,2)
    parameters_2 = [parameters_2 repmat(mean(parameters_2,2),1,((length(onset_1.onsets{2}))-size(parameters_2,2)))];
elseif length(onset_1.onsets{2})< size(parameters_2,2)
    parameters_2 = parameters_2(:,1:length(onset_1.onsets{2}));
end

if length(onset_2.onsets{1})> size(parameters_3,2)
    parameters_3 = [parameters_3 repmat(mean(parameters_3,2),1,((length(onset_2.onsets{1}))-size(parameters_3,2)))];
elseif length(onset_2.onsets{1})< size(parameters_3,2)
    parameters_3 = parameters_3(:,1:length(onset_2.onsets{1}));
end
    
if length(onset_2.onsets{2})> size(parameters_4,2)
    parameters_4 = [parameters_4 repmat(mean(parameters_4,2),1,((length(onset_2.onsets{2}))-size(parameters_4,2)))];
elseif length(onset_2.onsets{2})< size(parameters_4,2)
    parameters_4 = parameters_4(:,1:length(onset_2.onsets{2}));
end



if length(onset_1.onsets{3})> size(parameters_5,2)
    parameters_5 = [parameters_5 repmat(mean(parameters_5,2),1,((length(onset_1.onsets{3}))-size(parameters_5,2)))];
elseif length(onset_1.onsets{3})< size(parameters_5,2)
    parameters_5 = parameters_5(:,1:length(onset_1.onsets{3}));
end

if length(onset_1.onsets{4})> size(parameters_6,2)
    parameters_6 = [parameters_6 repmat(mean(parameters_6,2),1,((length(onset_1.onsets{4}))-size(parameters_6,2)))];
elseif length(onset_1.onsets{4})< size(parameters_6,2)
    parameters_6 = parameters_6(:,1:length(onset_1.onsets{4}));
end

if length(onset_2.onsets{3})> size(parameters_7,2)
    parameters_7 = [parameters_7 repmat(mean(parameters_7,2),1,((length(onset_2.onsets{3}))-size(parameters_7,2)))];
elseif length(onset_2.onsets{3})< size(parameters_7,2)
    parameters_7 = parameters_7(:,1:length(onset_2.onsets{3}));
end
    
if length(onset_2.onsets{4})> size(parameters_8,2)
    parameters_8 = [parameters_8 repmat(mean(parameters_8,2),1,((length(onset_2.onsets{4}))-size(parameters_8,2)))];
elseif length(onset_2.onsets{4})< size(parameters_8,2)
    parameters_8 = parameters_8(:,1:length(onset_2.onsets{4}));
end





% Modify output directory path
            output_dir = ['outputs/spm/New_First and second levels/Visit1/' Inter '/' frequenc '/sub-' sub '/'];
            if ~exist(output_dir, 'dir')
                    mkdir(output_dir);
            end

matlabbatch{1}.spm.stats.fmri_spec.dir = {output_dir};
matlabbatch{1}.spm.stats.fmri_spec.timing.units = 'secs';
matlabbatch{1}.spm.stats.fmri_spec.timing.RT = 2;
matlabbatch{1}.spm.stats.fmri_spec.timing.fmri_t = 16;
matlabbatch{1}.spm.stats.fmri_spec.timing.fmri_t0 = 8;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).scans = cellstr(spm_select('expand', fullfile(['data/fmri/sub-' sub '/ses-01'],['swrasub-' sub '_ses-01_task-Gonogo_acq-singleband_run-1_bold.nii'])));





matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(1).name = 'WG';
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(1).onset = onset_1.onsets{1};
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(1).duration = 1.8;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(1).tmod = 0;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(1).pmod(1).name = (frequenc);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(1).pmod(1).param = parameters_1 (Roi,:);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(1).pmod(1).poly = 1;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(1).orth = {};





matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(2).name = 'WNG';
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(2).onset = onset_1.onsets{2};
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(2).duration = 1.8;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(2).tmod = 0;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(2).pmod(1).name = (frequenc);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(2).pmod(1).param = parameters_2 (Roi,:);
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(2).pmod(1).poly = 1;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(2).orth = {};








matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(3).name = 'SG';
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(3).onset = onset_1.onsets{3};
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(3).duration = 1.8;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(3).tmod = 0;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(3).pmod(1).name = (frequenc);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(3).pmod(1).param = parameters_5 (Roi,:);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(3).pmod(1).poly = 1;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(3).orth = {};




matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(4).name = 'SNGcorr';
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(4).onset = onset_1.onsets{4};
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(4).duration = 1.8;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(4).tmod = 0;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(4).pmod(1).name = (frequenc);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(4).pmod(1).param = parameters_6 (Roi,:);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(4).pmod(1).poly = 1;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).cond(4).orth = {};




matlabbatch{1}.spm.stats.fmri_spec.sess(1).multi = {''};
matlabbatch{1}.spm.stats.fmri_spec.sess(1).regress = struct('name', {}, 'val', {});
matlabbatch{1}.spm.stats.fmri_spec.sess(1).multi_reg = reg_run1;
matlabbatch{1}.spm.stats.fmri_spec.sess(1).hpf = 128;




matlabbatch{1}.spm.stats.fmri_spec.sess(2).scans = cellstr(spm_select('expand', fullfile(['data/fmri/sub-' sub '/ses-01'],['swrasub-' sub '_ses-01_task-Gonogo_acq-singleband_run-2_bold.nii'])));
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(1).name = 'WG';
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(1).onset = onset_2.onsets{1};
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(1).duration = 1.8;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(1).tmod = 0;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(1).pmod(1).name = (frequenc);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(1).pmod(1).param = parameters_3 (Roi,:) ;
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(1).pmod(1).poly = 1;

matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(1).orth = {};



matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(2).name = 'WNG';
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(2).onset = onset_2.onsets{2};
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(2).duration = 1.8;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(2).tmod = 0;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(2).pmod(1).name = (frequenc);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(2).pmod(1).param = parameters_4 (Roi,:) ;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(2).pmod(1).poly = 1;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(2).orth = {};






matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(3).name = 'SG';
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(3).onset = onset_2.onsets{3};
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(3).duration = 1.8;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(3).tmod = 0;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(3).pmod(1).name = (frequenc);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(3).pmod(1).param = parameters_7 (Roi,:);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(3).pmod(1).poly = 1;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(3).orth = {};




matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(4).name = 'SNGcorr';
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(4).onset = onset_2.onsets{4};
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(4).duration = 1.8;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(4).tmod = 0;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(4).pmod(1).name = (frequenc);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(4).pmod(1).param = parameters_8 (Roi,:);
%%
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(4).pmod(1).poly = 1;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).cond(4).orth = {};









matlabbatch{1}.spm.stats.fmri_spec.sess(2).multi = {''};
matlabbatch{1}.spm.stats.fmri_spec.sess(2).regress = struct('name', {}, 'val', {});
matlabbatch{1}.spm.stats.fmri_spec.sess(2).multi_reg = reg_run2;
matlabbatch{1}.spm.stats.fmri_spec.sess(2).hpf = 128;



matlabbatch{1}.spm.stats.fmri_spec.bases.hrf.derivs = [0 0];
matlabbatch{1}.spm.stats.fmri_spec.volt = 1;
matlabbatch{1}.spm.stats.fmri_spec.global = 'None';
matlabbatch{1}.spm.stats.fmri_spec.mthresh = 0.8;
matlabbatch{1}.spm.stats.fmri_spec.mask = {''};
matlabbatch{1}.spm.stats.fmri_spec.cvi = 'AR(1)';
matlabbatch{2}.spm.stats.fmri_est.spmmat(1) = cfg_dep('fMRI model specification: SPM.mat File', substruct('.','val', '{}',{1}, '.','val', '{}',{1}, '.','val', '{}',{1}), substruct('.','spmmat'));
matlabbatch{2}.spm.stats.fmri_est.write_residuals = 0;
matlabbatch{2}.spm.stats.fmri_est.method.Classical = 1;
matlabbatch{3}.spm.stats.con.spmmat(1) = cfg_dep('Model estimation: SPM.mat File', substruct('.','val', '{}',{2}, '.','val', '{}',{1}, '.','val', '{}',{1}), substruct('.','spmmat'));



 matlabbatch{3}.spm.stats.con.consess{1}.tcon.name = 'WNG_WG>SNG-SG';
                matlabbatch{3}.spm.stats.con.consess{1}.tcon.weights = [-1 0 1 0 1 0 -1 0 0 0 0 0 0 0];
                matlabbatch{3}.spm.stats.con.consess{1}.tcon.sessrep = 'replsc';

                matlabbatch{3}.spm.stats.con.consess{2}.tcon.name = '(WNG_WG)*PM>(SNG-SG)*PM';
                matlabbatch{3}.spm.stats.con.consess{2}.tcon.weights = [-1 0 1 0 1 0 -1 0 0 0 0 0 0 0];
                matlabbatch{3}.spm.stats.con.consess{2}.tcon.sessrep = 'replsc';





matlabbatch{3}.spm.stats.con.delete = 0;

spm_jobman('run', matlabbatch);
clear ('matlabbatch');
disp(i)
continue;
            end
end
    
% end


% clear ('matlabbatch');

%-----------------------------------------------------------------------
% Adjusted for consolidating all subjects into one group and simplifying the contrasts
%-----------------------------------------------------------------------
condition_names = {'WNG_WG_SNG_SG', 'PM_WNG_WG_SNG_SG'};
condition = {'0001', '0002'};

for j = 1:length(condition)
    cond = condition{j};
    second_level_cond = {};

    % Gather all the contrast files for this condition
    for k = 1:length(subjects)
        sub = subjects{k};
        con_file = ['outputs/spm/New_First and second levels/Visit1/' Inter '/' frequenc '/sub-' sub '/con_' cond '.nii,1'];
        second_level_cond = [second_level_cond; {con_file}];
    end

    % Setup the second-level analysis directory and run the analysis
    second_level_dir = ['outputs/spm/New_First and second levels/Visit1/' Inter '/' frequenc '/' condition_names{j} '/'];
    if ~exist(second_level_dir, 'dir')
        mkdir(second_level_dir);
    end

    matlabbatch{1}.spm.stats.factorial_design.dir = {second_level_dir};
    matlabbatch{1}.spm.stats.factorial_design.des.t1.scans = second_level_cond;
    matlabbatch{1}.spm.stats.factorial_design.cov = struct('c', {}, 'cname', {}, 'iCFI', {}, 'iCC', {});
    matlabbatch{1}.spm.stats.factorial_design.multi_cov = struct('files', {}, 'iCFI', {}, 'iCC', {});
    matlabbatch{1}.spm.stats.factorial_design.masking.tm.tm_none = 1;
    matlabbatch{1}.spm.stats.factorial_design.masking.im = 1;
    matlabbatch{1}.spm.stats.factorial_design.masking.em = {''};
    matlabbatch{1}.spm.stats.factorial_design.globalc.g_omit = 1;
    matlabbatch{1}.spm.stats.factorial_design.globalm.gmsca.gmsca_no = 1;
    matlabbatch{1}.spm.stats.factorial_design.globalm.glonorm = 1;
    
    spm_jobman('run', matlabbatch);
    clear('matlabbatch');

    % Estimate the specified model
    matlabbatch{1}.spm.stats.fmri_est.spmmat = {fullfile(second_level_dir, 'SPM.mat')};
    matlabbatch{1}.spm.stats.fmri_est.write_residuals = 0;
    matlabbatch{1}.spm.stats.fmri_est.method.Classical = 1;
    spm_jobman('run', matlabbatch);
    clear('matlabbatch');
end
end
end
