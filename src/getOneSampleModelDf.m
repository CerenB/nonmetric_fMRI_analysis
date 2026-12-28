function df = getOneSampleModelDf(modelFile, subjects)
  % Verify that n-1 describes this saved one-sample group model.
  n = numel(subjects);
  if n < 2 || numel(unique(subjects)) ~= n
    error('getOneSampleModelDf:invalidSubjects', ...
          'opt.subjects must contain at least two distinct subjects.');
  end
  if exist(modelFile, 'file') ~= 2
    error('getOneSampleModelDf:missingModel', 'Model not found: %s', modelFile);
  end
  model = load(modelFile, 'SPM');
  if ~isfield(model, 'SPM') || ~isfield(model.SPM, 'xY') || ...
          ~isfield(model.SPM.xY, 'P') || ~isfield(model.SPM, 'xX') || ...
          ~isfield(model.SPM.xX, 'X') || ~isfield(model.SPM.xX, 'erdf')
    error('getOneSampleModelDf:invalidModel', ...
          'Model is missing its input paths or design: %s', modelFile);
  end

  paths = cellstr(model.SPM.xY.P);
  modelSubjects = cell(size(paths));
  for i = 1:numel(paths)
    match = regexp(paths{i}, '(?:^|[\\/])sub-([^\\/_,]+)', 'tokens', 'once');
    if isempty(match)
      error('getOneSampleModelDf:missingSubject', ...
            'Cannot identify a subject in model input: %s', paths{i});
    end
    modelSubjects{i} = match{1};
  end
  expectedSubjects = regexprep(subjects(:), '^sub-', '');
  if numel(paths) ~= n || numel(unique(modelSubjects)) ~= n || ...
          ~isequal(sort(modelSubjects(:)), sort(expectedSubjects))
    error('getOneSampleModelDf:subjectMismatch', ...
          'Model subjects do not match opt.subjects: %s', modelFile);
  end

  design = model.SPM.xX.X;
  df = model.SPM.xX.erdf;
  if ~isequal(size(design), [n, 1]) || any(~isfinite(design(:))) || ...
          design(1) == 0 || any(abs(design - design(1)) > 1e-10) || ...
          ~isscalar(df) || ~isfinite(df) || abs(df - (n - 1)) > 1e-8
    error('getOneSampleModelDf:unexpectedDesign', ...
          'Model is not a simple one-sample design with df = n-1: %s', modelFile);
  end
end
