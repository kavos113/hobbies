const CLASS_NAME = 'ULSxyf';

const deleteAIAbstract = (search: HTMLDivElement) => {
  const aiDiv = search.getElementsByClassName(CLASS_NAME);
  Array.from(aiDiv).forEach((e) => {
    e.remove();
  });
};

deleteAIAbstract(document.getElementById('search') as HTMLDivElement);
