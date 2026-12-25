const CLASS_NAME = 'ULSxyf';
const JSNAME = 'Ya7sxe';
const AITEXT = 'AI による概要';

const deleteAIAbstract = (search: HTMLDivElement) => {
  const aiDiv = search.getElementsByClassName(CLASS_NAME);
  Array.from(aiDiv).forEach((e) => {
    if (e.innerHTML.includes(AITEXT)) {
      e.remove();
    }
  });
};

const deleteTopAIAbstract = (main: HTMLDivElement) => {
  const aiDiv = main.querySelector(`div[jsname=${JSNAME}]`);
  if (aiDiv && aiDiv.innerHTML.includes(AITEXT)) {
    aiDiv.remove();
  }
};

const search = document.getElementById('search');
search && deleteAIAbstract(search as HTMLDivElement);

const main = document.querySelector("div[role='main']");
main && deleteTopAIAbstract(main as HTMLDivElement);
