% this is a quick and easy wat to convert the GLM tmaps into zmaps
% we are only converting the group level maps.
% subject level will be done elsewhere to SNR calculation see script
% calculatePeakSNR.m

% we only use GLM results - meaning only Nonmetric design + GLM analysis
% tmap


df =20; % number of subjects - 2, Nonmetric 9, RhythmBlock 20
% mainpath = ['/Users/battal/Cerens_files/fMRI/Processed/RhythmCateg/',...
%     'Nonmetric/nonmetric_derivatives_cpp_spm-stats/group/'...
%     'task-Nonmetric_space-MNI_FWHM-6_conFWHM-8_sub013-sub023/'];
mainpath = ['/Users/battal/Cerens_files/fMRI/Processed/RhythmCateg/', ...
            'RhythmBlock/derivatives/cpp_spm-stats/group/', ...
            'task-RhythmBlock_space-MNI_FWHM-6_conFWHM-8_desc-allTappers'];

conditions = {'AllCateg', 'block_complex', 'block_simple', ...
              'CategA_gt_CategB', 'CategB_gt_CategA'}; %'block_nonmetric', 

for iCondition = 1: length(conditions)
    
    %find the path
    inputImagePath = fullfile(mainpath,conditions{iCondition});
    % select the file to be converted to zmap
    inputImgName = spm_select('FPList', inputImagePath, '.*spmT.nii$');
    %convert
    [img, outputName] = convertTstatsToZscore(inputImgName,  df);
    
end
iCondition = 5;
% % all sounds
% inputImagePath = fullfile(mainpath,'AllCateg');
% % inputImgName = fullfile(inputImagePath, 'Nonmetric_AllSounds_p0001_uncorr_s6_con8.nii');
% inputImgName = spm_select('FPList', inputImagePath, '.*spmT.nii$'); 
% [img, outputName] = convertTstatsToZscore(inputImgName,  df);
% 
% 
% % block_complex
% inputImagePath = fullfile(mainpath,'block_nonmetric');
% inputImgName = fullfile(inputImagePath, 'Nonmetric_NonmetricVsRest_s6_con8_p0001_uncorr.nii');
% [img, outputName] = convertTstatsToZscore(inputImgName,  df);
% 
% 
% % block_simple
% inputImagePath = fullfile(mainpath,'block_simple');
% inputImgName = fullfile(inputImagePath, 'Nonmetric_SimpleVsRest_s6_con8_p0001_uncorr.nii');
% [img, outputName] = convertTstatsToZscore(inputImgName,  df);
% 
% 
% 
% % block_simple vs. nonmetric
% inputImagePath = fullfile(mainpath,'CategA_gt_CategB');
% inputImgName = fullfile(inputImagePath, 'Nonmetric_SimplevsNonmetric_s6_con8_p0001_uncorr.nii');
% [img, outputName] = convertTstatsToZscore(inputImgName,  df);
% 
% % block_nonmetric vs. simple
% inputImagePath = fullfile(mainpath,'CategB_gt_CategA');
% inputImgName = fullfile(inputImagePath, 'Nonmetric_SimplevsNonmetric_s6_con8_p0001_uncorr.nii');
% [img, outputName] = convertTstatsToZscore(inputImgName,  df);




