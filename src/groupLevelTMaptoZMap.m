% Convert selected group-level GLM T maps to Z maps.
% Set this folder and opt.subjects to the group used to estimate the models.
opt = getOptionNonmetric();
mainpath = ['/Users/battal/Cerens_files/fMRI/Processed/RhythmCateg/', ...
            'Nonmetric/nonmetric_derivatives_cpp_spm-stats/group/', ...
            'task-Nonmetric_space-MNI_FWHM-6_conFWHM-8_sub013-sub023'];

conditions = {'AllCateg', 'block_nonmetric', 'block_simple', ...
              'CategA_gt_CategB', 'CategB_gt_CategA'};
inputImages = cell(size(conditions));
degreesOfFreedom = zeros(size(conditions));

% Check all models and inputs before writing any output maps.
for iCondition = 1:numel(conditions)
  inputImagePath = fullfile(mainpath, conditions{iCondition});
  modelFile = fullfile(inputImagePath, 'SPM.mat');
  degreesOfFreedom(iCondition) = getOneSampleModelDf(modelFile, opt.subjects);

  inputImgName = spm_select('FPList', inputImagePath, '.*spmT.nii$');
  if isempty(inputImgName) || size(inputImgName, 1) ~= 1
    error('groupLevelTMaptoZMap:invalidInput', ...
          'Expected one selected *spmT.nii map in %s.', inputImagePath);
  end
  inputImages{iCondition} = strtrim(inputImgName);
end

for iCondition = 1:numel(conditions)
  fprintf('Converting %s with df = %g\n', conditions{iCondition}, ...
          degreesOfFreedom(iCondition));
  convertTstatsToZscore(inputImages{iCondition}, degreesOfFreedom(iCondition));
end
