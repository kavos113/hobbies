const CLASS_NAME = 'ULSxyf';
const JSNAME = 'Ya7sxe';

const deleteAIAbstract = (search: HTMLDivElement) => {
  const aiDiv = search.getElementsByClassName(CLASS_NAME);
  Array.from(aiDiv).forEach((e) => {
    e.remove();
  });
};

const deleteTopAIAbstract = (main: HTMLDivElement) => {
  const aiDiv = main.querySelector(`div[jsname=${JSNAME}]`);
  aiDiv?.remove();
};

const search = document.getElementById('search');
search && deleteAIAbstract(search as HTMLDivElement);

const main = document.querySelector("div[role='main']");
main && deleteTopAIAbstract(main as HTMLDivElement);
