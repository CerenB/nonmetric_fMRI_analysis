function testOneSampleModelDf()
  modelFile = [tempname, '.mat'];
  cleanup = onCleanup(@() delete(modelFile));
  SPM.xY.P = {'/data/sub-013/con.nii'; '/data/sub-023/con.nii'};
  SPM.xX.X = ones(2, 1);
  SPM.xX.erdf = 1;
  save(modelFile, 'SPM');
  assert(getOneSampleModelDf(modelFile, {'023', '013'}) == 1);

  try
    getOneSampleModelDf(modelFile, {'013', '024'});
    error('testOneSampleModelDf:expectedError', 'Mismatched subjects were accepted.');
  catch exception
    assert(strcmp(exception.identifier, 'getOneSampleModelDf:subjectMismatch'));
  end
  SPM.xX.X = [1 0; 1 1];
  save(modelFile, 'SPM');
  try
    getOneSampleModelDf(modelFile, {'013', '023'});
    error('testOneSampleModelDf:expectedError', 'A covariate model was accepted.');
  catch exception
    assert(strcmp(exception.identifier, 'getOneSampleModelDf:unexpectedDesign'));
  end
end
