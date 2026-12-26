// bench <case> <reps> [<threads>, by default 1]: prints seconds (minimum over reps) and a checksum of all trees and predictions. A change that only makes the engine faster must keep
// the checksum: see metadata/audits/engine_audit.md. Used by scripts/compiled_code_audit.py. The time is that of building, for `predict` that of predicting.
// For perf record --control=fifo:ctl,ack the environment variables YARF_PERF_CTL and YARF_PERF_ACK name the two pipes. Then only the engine is recorded, not the making of
// the data and the checksum.
#include "yarf_forest.h"
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <memory>
#include <string>
using namespace yarf;
static std::uint64_t H=1469598103934665603ULL;  // the checksum, much like FNV-1a
static void mix(const void* p,std::size_t n){const unsigned char*c=(const unsigned char*)p;for(std::size_t i=0;i<n;i++){H^=c[i];H*=1099511628211ULL;}}
// miss: the share of missing values; levels: the number of values of every other feature, 0: all differ; npred: rows to predict
struct Case{int n,p,trees,mtry,nodesize,classes;double miss;int levels;int npred;};
static void hook(Node& nd,double& r,std::string& e)noexcept{guard(e,[&]{VectorXd y=nd.node_ys();nd.y_pred=median(y);r=(y.array()-nd.y_pred).abs().sum();});}
// turns the recording of perf on or off, and waits until it is
static void record(bool on){
  static std::FILE* const ctl=std::getenv("YARF_PERF_CTL")?std::fopen(std::getenv("YARF_PERF_CTL"),"w"):nullptr;
  static std::FILE* const ack=ctl&&std::getenv("YARF_PERF_ACK")?std::fopen(std::getenv("YARF_PERF_ACK"),"r"):nullptr;
  if(!ctl||!ack)return;
  std::fputs(on?"enable\n":"disable\n",ctl);std::fflush(ctl);
  char line[16];if(!std::fgets(line,sizeof line,ack))std::abort();
}
int main(int argc,char**argv){
  std::string w=argv[1];int reps=std::atoi(argv[2]);const int threads=argc>3?std::atoi(argv[3]):1;
  Case c;
  if(w=="reg5k") c={5000,10,12,3,5,0,0,0,0};
  else if(w=="reg500") c={500,13,300,4,5,0,0,40,0};
  else if(w=="cls5k") c={5000,10,12,3,1,3,0,0,0};
  else if(w=="miss") c={3000,10,12,3,5,0,0.1,0,0};
  else if(w=="reg50k") c={50000,10,1,3,5,0,0,0,0};
  else if(w=="predict") c={2000,10,100,3,5,0,0,0,40000};
  else if(w=="wide") c={300,2000,60,44,5,0,0,0,0};
  else if(w=="converge") c={200,10,10000,3,5,0,0,0,0};
  else if(w=="hook") c={400,5,15,2,5,0,0,0,0};
  else return 1;
  auto poll=[]{};double best=1e9;
  for(int r=0;r<reps;r++){ H=1469598103934665603ULL;Random g(11);TrainingData d;d.n=c.n;d.p=c.p;d.is_a_regression=c.classes==0;d.X.resize(c.n,c.p);d.y.resize(c.n);d.Xother.resize(c.n,0);
    for(int j=0;j<c.p;j++)for(int i=0;i<c.n;i++){double v=g.rand();if(c.levels&&j%2)v=g.rand_int(c.levels);d.X(i,j)=g.rand()<c.miss?MISSING:v;}
    for(int i=0;i<c.n;i++){double a=d.X(i,0),b=d.X(i,1);if(a!=a)a=0;if(b!=b)b=1;double s=3*a+b*b+g.rand();d.y[i]=c.classes?1+std::min(c.classes-1,(int)s):s;}
    std::vector<std::vector<int>> boot(c.trees);std::vector<std::int64_t> seeds;for(auto&b:boot){for(int i=0;i<c.n;i++)b.push_back(g.rand_int(c.n));seeds.push_back(g.rand_int(1<<30));}
    Settings s;s.mtry=c.mtry;s.nodesize=c.nodesize;if(w=="converge"){s.stop_at_convergence=true;s.sample_size=c.n;boot.clear();}
    record(true);std::unique_ptr<ForestModel> model(new ForestModel(std::move(d),s,std::move(boot),{},seeds,5));ForestModel& m=*model;if(w=="hook")m.set_hooks([](Hooks&h){h.cost_single_node=&hook;});
    auto t0=std::chrono::steady_clock::now();m.build(threads);m.wait(poll);auto t1=std::chrono::steady_clock::now();record(false);
    if(c.npred){std::vector<double>X((std::size_t)c.npred*c.p);for(auto&x:X)x=g.rand();record(true);t0=std::chrono::steady_clock::now();auto y=m.predict(X.data(),c.npred,1,poll);t1=std::chrono::steady_clock::now();record(false);mix(y.data(),y.size()*8);}
    best=std::min(best,std::chrono::duration<double>(t1-t0).count());
    record(true);auto oob=m.predict_out_of_bag(1,poll);record(false);mix(oob.data(),oob.size()*8);
    // hash the nodes, not serialize(), whose time stamp changes
    for(int t=0;t<c.trees;t++){if(!m.completed(t))continue;std::vector<const Node*>todo(1,m.tree(t).root);while(!todo.empty()){const Node&q=*todo.back();todo.pop_back();mix(&q.split_attribute,4);mix(&q.split_value,8);mix(&q.node_cost,8);mix(&q.y_pred,8);char f=q.is_leaf+2*q.split_on_missing+4*q.send_missing_data_right;mix(&f,1);auto ix=q.indices();mix(ix.data(),ix.size()*4);if(!q.is_leaf){todo.push_back(q.right);todo.push_back(q.left);}}}
    record(true);model.reset();record(false);
  }
  std::printf("%s %.5f %016llx\n",w.c_str(),best,(unsigned long long)H);
}
