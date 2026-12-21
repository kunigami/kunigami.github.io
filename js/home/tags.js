const toTitle = {
    'review': 'Book Review',
}

function titleize(name) {
    if (name in toTitle) {
        return toTitle[name];
    }
    const re = /[ \_]/;
    return name.split(re).map(word => capitalize(word)).join(' ');
}

function capitalize(s) {
    return s.charAt(0).toUpperCase() + s.slice(1)
}

class TagsApp extends React.Component {
  render() {
        const {postsByTag} = this.props;

        const uncategorizedTags = Object.keys(postsByTag).sort().filter(tag => categoryForTag(tag) === uncategorized);
        const tagsHierarchyWithAllTags = {
            ...tagsHierarchy,
            [uncategorized]: uncategorizedTags,
        };

        const content = Object.entries(tagsHierarchyWithAllTags).map(([parent, tags]) => {
            const content = tags.filter(tag => tag in postsByTag).map(tag => {
                const postsContent = postsByTag[tag]
                    .sort((postA, postB) => postA.title.localeCompare(postB.title))
                    .map(({title, url}) => <li><a href={url}>{title}</a></li>);
                return (<div>
                    <h3 key={tag}><a name={tag}>{titleize(tag)}</a></h3>
                    <ul>
                        {postsContent}
                    </ul>
                </div>);
            });
          return (
            <div>
                <h2 key={parent}>{titleize(parent)}</h2>
                {content}
            </div>
        );
      });



    return <div> {content} </div>;
  }
}

const encoded_data = document.getElementsByName('tags')[0].content;
const data = JSON.parse(encoded_data);


ReactDOM.render(<TagsApp postsByTag={data} />, document.querySelector("#app"));
